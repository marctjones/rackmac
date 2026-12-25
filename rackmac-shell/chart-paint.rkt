#lang racket/base
;; Draws a chart of rackmac-sheets/chart.rkt in a box: for a sheet's charts (sheets.rkt) and for those on slides. It needs no element and no theme, so it can
;; draw in a picture as well as in a window. The arithmetic of its axes is in rackmac-sheets/chart-scale.rkt.
(require racket/contract/base racket/list racket/math racket/string
         (only-in "../rally/rally/draw.rkt" call-with-clip draw-label! fill-path! fill-rect! fit-text font gfx? gfx-set-smoothing! path stroke-line! text-size)
         "../rackmac-sheets/chart.rkt" "../rackmac-sheets/chart-scale.rkt" "../rackmac-sheets/number-format.rkt" "../rackmac-slides/outline.rkt")
(provide
 (contract-out
  ;; x, y, w, h: the box. unit: how much of what it is measured in makes a point, 1 on a slide. ground: what is behind a chart that does not say, or #f.
  ;; family: as font takes it, for the words.
  [paint-chart! (->* (gfx? chart? real? real? real? real?) (#:unit (>/c 0) #:ground (or/c #f string?) #:family any/c) void?)]))

(define axis-ink "#a6a6a6")
(define most-labels 200)         ; values written at points

;; One colour for a fill: a gradient's in its middle.
(define (plain fill [usual "#808080"])
  (cond [(string? fill) fill]
        [(and (pair? fill) (memq (car fill) '(linear radial))) (let ([stops (last fill)]) (cdr (list-ref stops (quotient (length stops) 2))))]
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
  (define words (font #:family family #:size size))
  (define big (font #:family family #:size (* 1.3 size)))
  (define ink (or (chart-ink c) "#404040"))
  (define pad (* 0.7 size))
  (define-values (_w line) (text-size "0" words))
  (when (and (> w (* 4 pad)) (> h (* 4 pad)))
    (define inside (box (+ x pad) (+ y pad) (- w (* 2 pad)) (- h (* 2 pad))))
    (define below (paint-title! g (chart-title c) inside big ink pad))
    (define area (paint-legend! g c below words ink line size))
    (when (and (> (box-w area) (* 2 size)) (> (box-h area) (* 2 size)))
      (gfx-set-smoothing! g 'smoothed)
      (if (eq? (group-kind (first (chart-groups c))) 'pie)
          (paint-pie! g c (first (chart-groups c)) area words ink line)
          (paint-axes! g c area words ink line size unit))
      (gfx-set-smoothing! g 'aligned))))

(define (width-of s f) (let-values ([(w _h) (text-size s f)]) w))
(define (widest all f) (for/fold ([m 0]) ([s all]) (max m (width-of s f))))
(define (centred! g s x y room f ink) (let ([t (fit-text s room f)]) (draw-label! g t (- x (/ (width-of t f) 2)) y f ink)))

(define (paint-title! g title b f ink pad)
  (cond
    [title
     (define-values (_w high) (text-size "0" f))
     (centred! g title (+ (box-x b) (/ (box-w b) 2)) (box-y b) (box-w b) f ink)
     (box (box-x b) (+ (box-y b) high (/ pad 2)) (box-w b) (- (box-h b) high (/ pad 2)))]
    [else b]))

;; ---- the legend -------------------------------------------------------------------------------------

;; (cons words colour): a pie's slices, or the series.
(define (legend-entries c)
  (define g (first (chart-groups c)))
  (if (eq? (group-kind g) 'pie)
      (let ([s (and (pair? (group-series g)) (first (group-series g)))])
        (for/list ([i (in-range (if s (vector-length (series-values s)) 0))]) (cons (category c i) (part-color s i))))
      (for*/list ([g (in-list (chart-groups c))] [s (in-list (group-series g))]) (cons (series-name s) (series-color g s)))))
(define (category c i) (if (< i (vector-length (chart-categories c))) (vector-ref (chart-categories c) i) (number->string (add1 i))))
(define (part-color s i) (plain (hash-ref (series-parts s) i (series-fill s))))
(define (series-color g s)
  (cond [(eq? (group-kind g) 'bar) (plain (series-fill s))] [(series-line s) => (lambda (l) (plain (vector-ref l 1)))] [else (plain (series-mark-fill s))]))

;; Gives what is left of the box.
(define (paint-legend! g c b f ink line size)
  (define at (chart-legend c))
  (define all (if at (legend-entries c) '()))
  (define sign (* 0.7 size))
  (define gap (* 0.5 size))
  (define (entry! e x y room)
    (fill-rect! g (cdr e) x (+ y (/ (- line sign) 2)) sign sign)
    (draw-label! g (fit-text (car e) room f) (+ x sign gap) y f ink))
  (cond
    [(null? all) b]
    [(memq at '(left right))
     (define room (min (* 0.35 (box-w b)) (+ 1 (widest (map car all) f))))
     (define wide (+ sign gap room))
     (define fits (max 1 (quotient (exact-floor (box-h b)) (exact-ceiling (* 1.2 line)))))
     (define shown (if (> (length all) fits) (take all fits) all))
     (define x (if (eq? at 'left) (box-x b) (- (box-right b) wide)))
     (define top (+ (box-y b) (/ (- (box-h b) (* 1.2 line (length shown))) 2)))
     (for ([e (in-list shown)] [i (in-naturals)]) (entry! e x (+ top (* 1.2 line i)) room))
     (box (if (eq? at 'left) (+ (box-x b) wide size) (box-x b)) (box-y b) (- (box-w b) wide size) (box-h b))]
    [else
     (define between (* 1.2 size))
     (define (wide e) (min (box-w b) (+ sign gap 1 (width-of (car e) f))))
     ;; rows of entries, each as many as fit; no more than a third of the box
     (define rows
       (for/fold ([rows '()] [now '()] [used 0] #:result (reverse (if (null? now) rows (cons (reverse now) rows)))) ([e (in-list all)])
         (define its (wide e))
         (if (and (pair? now) (> (+ used between its) (box-w b))) (values (cons (reverse now) rows) (list e) its) (values rows (cons e now) (+ used (if (null? now) 0 between) its)))))
     (define fits (max 1 (exact-floor (/ (box-h b) 3 1.2 line))))
     (define shown (if (> (length rows) fits) (take rows fits) rows))
     (define high (* 1.2 line (length shown)))
     (define top (if (eq? at 'top) (box-y b) (- (box-bottom b) high)))
     (for ([row (in-list shown)] [i (in-naturals)])
       (define whole (+ (apply + (map wide row)) (* between (sub1 (length row)))))
       (for/fold ([x (+ (box-x b) (/ (- (box-w b) whole) 2))]) ([e (in-list row)])
         (entry! e x (+ top (* 1.2 line i)) (max 1 (- (wide e) sign gap)))
         (+ x (wide e) between)))
     (box (box-x b) (if (eq? at 'top) (+ top high (/ size 2)) (box-y b)) (box-w b) (- (box-h b) high (/ size 2)))]))

;; ---- pies -------------------------------------------------------------------------------------------

(define percent-format (parse-number-format "0%"))
(define (shown v format) (let-values ([(s _color) (format-number format v)]) (string-trim s)))
(define (words-at c s i v share)
  (string-join
   (for/list ([what (in-list (series-said s))] #:unless (and (eq? what 'percent) (not share)))
     (case what [(series) (series-name s)] [(category) (category c i)] [(value) (shown v (series-format s))] [else (shown share percent-format)]))
   ", "))

(define (paint-pie! g c its b f ink line)
  (define all (if (> (group-hole its) 0) (group-series its) (take (group-series its) (min 1 (length (group-series its))))))
  (define-values (cx cy) (values (+ (box-x b) (/ (box-w b) 2)) (+ (box-y b) (/ (box-h b) 2))))
  (define radius (* 1/2 (min (box-w b) (box-h b)) (if (ormap (lambda (s) (pair? (series-said s))) all) 0.86 0.98)))
  (define hole (* radius (group-hole its)))
  (define ring (/ (- radius hole) (max 1 (length all))))
  (define-values (labels) '())
  (for ([s (in-list all)] [k (in-naturals)])
    (define-values (inner outer) (values (+ hole (* k ring)) (+ hole (* (add1 k) ring))))
    ;; a value below zero counts as if it were above, as in Excel
    (define values-now (for/list ([v (in-vector (series-values s))]) (abs (or v 0))))
    (define whole (apply + values-now))
    (when (> whole 0)
      (for/fold ([from (/ (group-turn its) 360)]) ([v (in-list values-now)] [i (in-naturals)])
        (define share (/ v whole))
        (define to (+ from share))
        (when (> share 0)
          (define color (part-color s i))
          (fill-path! g color (path (slice inner outer from to)) cx cy)
          (when (< share 1)
            (define-values (dx dy) (around from))
            (stroke-line! g "#ffffff" (max 0.75 (/ radius 120)) (+ cx (* inner dx)) (+ cy (* inner dy)) (+ cx (* outer dx)) (+ cy (* outer dy))))
          (define said (words-at c s i (vector-ref (series-values s) i) (exact->inexact share)))
          (unless (string=? said "")
            (define-values (dx dy) (around (/ (+ from to) 2)))
            (define far (if (> inner 0) (/ (+ inner outer) 2) (* 0.68 outer)))
            (define inside? (< (width-of said f) (* 1.1 far (min 1 (* 2 pi share)))))
            (define at (if inside? far (+ outer (* 0.6 line))))
            (when (or inside? (> share 0.01))
              (set! labels (cons (list said (+ cx (* at dx)) (- (+ cy (* at dy)) (/ line 2)) (if inside? (if (dark? color) "#ffffff" "#000000") ink) (if inside? 0 dx)) labels)))))
        to)))
  (for ([l (in-list labels)])
    (define-values (said x y its-ink side) (apply values l))
    (define wide (width-of said f))
    ;; beside the pie the words begin or end there
    (draw-label! g said (- x (* wide (/ (- 1 side) 2))) y f its-ink)))
;; Parts of a turn, from the top on to the right.
(define (around part) (let ([a (* 2 pi part)]) (values (sin a) (- (cos a)))))
(define (slice inner outer from to)
  (define n (max 2 (exact-ceiling (* 120 (- to from)))))
  (define (arc r from to) (for/list ([i (in-range (add1 n))]) (let-values ([(dx dy) (around (+ from (* (/ i n) (- to from))))]) (list 'line (* r dx) (* r dy)))))
  (define steps (append (arc outer from to) (if (> inner 0) (arc inner to from) (list (list 'line 0 0)))))
  (append (list (cons 'move (cdr (first steps)))) (rest steps) '((close))))

;; ---- axes -------------------------------------------------------------------------------------------

(define no-axis (axis #f #f #t #f #f #f #f #f #f #f))

(define (paint-axes! g c b f ink line size unit)
  (define groups (chart-groups c))
  (define sideways? (group-sideways? (first groups)))
  (define scatter? (eq? (group-kind (first groups)) 'scatter))
  (define count (max 1 (vector-length (chart-categories c)) (for*/fold ([n 0]) ([g (in-list groups)] [s (in-list (group-series g))]) (max n (vector-length (series-values s))))))
  (define rows (for/list ([g (in-list groups)]) (stack-values (map (lambda (s) (filled s (chart-blanks c))) (group-series g)) (group-stacked g))))
  (define across (or (group-across (first groups)) no-axis))
  (define (labels? a) (and (not (axis-hidden? a)) (axis-labels? a)))
  (define-values (long high) (if sideways? (values (box-h b) (box-w b)) (values (box-w b) (box-h b))))

  ;; the axis of the values, and a second one
  (define (up-axis second?)
    (define mine (for/list ([g (in-list groups)] [r (in-list rows)] #:when (eq? second? (group-second? g))) (cons g r)))
    (and (pair? mine)
         (let* ([a (or (group-up (car (first mine))) no-axis)]
                [all (for*/list ([m (in-list mine)] [r (in-list (cdr m))] [v (in-vector r)] #:when v) (cdr v))]
                [percent? (for/or ([m (in-list mine)]) (eq? (group-stacked (car m)) 'percent))]
                [its (scale-for a (if (null? all) '(0) all) (exact-floor (/ high (* (if sideways? 5 2.6) line))) (for/or ([m (in-list mine)]) (eq? (group-kind (car m)) 'bar)) percent?)]
                [format (or (axis-format a) (if percent? percent-format (let ([s (append-map (lambda (m) (group-series (car m))) mine)]) (if (null? s) general-format (series-format (first s))))))])
           (list a its (for/list ([t (in-list (scale-ticks its))]) (shown t format))))))
  (define up (or (up-axis #f) (up-axis #t)))
  (define second (and (up-axis #f) (up-axis #t)))
  (define-values (up-a up-scale up-words) (apply values up))

  ;; that of the categories, or of the x values
  (define x-scale
    (and scatter?
         (let ([all (for*/list ([g (in-list groups)] [s (in-list (group-series g))] #:when (series-xs s) [x (in-vector (series-xs s))] #:when x) x)])
           (scale-for across (if (null? all) '(0) all) (exact-floor (/ long (* 5 line))) #f #f))))
  (define across-words
    (if scatter? (for/list ([t (in-list (scale-ticks x-scale))]) (shown t (or (axis-format across) general-format))) (for/list ([i (in-range count)]) (category c i))))

  ;; the room of the words round the plot
  (define gap (* 0.5 size))
  (define-values (left-a left-words bottom-a) (if sideways? (values across across-words up-a) (values up-a up-words across)))
  (define left-room (if (labels? left-a) (+ gap (min (* 0.35 (box-w b)) (widest (if (> (length left-words) 300) (take left-words 300) left-words) f))) 0))
  (define right-room (if (and second (not sideways?) (labels? (first second))) (+ gap (widest (third second) f)) (* 0.5 size)))
  (define top-title (axis-title left-a))
  (define top-room (+ (/ line 2) (if top-title (* 1.3 line) 0)))
  (define bottom-title (axis-title bottom-a))
  (define bottom-room (+ (if (labels? bottom-a) (+ gap line) (/ line 2)) (if bottom-title (* 1.3 line) 0)))
  (define plot (box (+ (box-x b) left-room) (+ (box-y b) top-room) (- (box-w b) left-room right-room) (- (box-h b) top-room bottom-room)))
  (when (and (> (box-w plot) size) (> (box-h plot) size))
    ;; a point by its parts along the two axes, each from 0 to 1
    (define (at a u) (if sideways? (cons (+ (box-x plot) (* u (box-w plot))) (- (box-bottom plot) (* a (box-h plot)))) (cons (+ (box-x plot) (* a (box-w plot))) (- (box-bottom plot) (* u (box-h plot))))))
    (define (rule! color a0 u0 a1 u1) (let ([p (at a0 u0)] [q (at a1 u1)]) (stroke-line! g color (max 0.75 (* 0.75 unit)) (car p) (cdr p) (car q) (cdr q))))
    (define (place-of i) (let ([p (/ (+ i 1/2) count)]) (if (axis-backwards? across) (- 1 p) p)))

    (when top-title (draw-label! g (fit-text top-title (box-w b) f) (box-x b) (box-y b) f ink))
    (when bottom-title (centred! g bottom-title (+ (box-x plot) (/ (box-w plot) 2)) (- (box-bottom b) line) (box-w plot) f ink))
    (gfx-set-smoothing! g 'aligned)
    (when (axis-grid up-a) (for ([t (in-list (scale-ticks up-scale))]) (let ([u (scale-part up-scale t)]) (rule! (axis-grid up-a) 0 u 1 u))))
    (when (axis-grid across)
      (for ([a (in-list (if scatter? (map (lambda (t) (scale-part x-scale t)) (scale-ticks x-scale)) (for/list ([i (in-range (add1 (min count 500)))]) (/ i (min count 500)))))])
        (rule! (axis-grid across) a 0 a 1)))
    (gfx-set-smoothing! g 'smoothed)

    (call-with-clip g (- (box-x plot) (* 3 unit)) (- (box-y plot) (* 3 unit)) (+ (box-w plot) (* 6 unit)) (+ (box-h plot) (* 6 unit))
      (lambda ()
        (for ([its (in-list groups)] [r (in-list rows)])
          (define scale (if (and second (group-second? its)) (second-scale second) up-scale))
          (if (eq? (group-kind its) 'bar)
              (paint-bars! g its r scale count across at)
              (paint-lines! g c its r scale x-scale place-of at unit)))))

    (gfx-set-smoothing! g 'aligned)
    (define zero (max 0 (min 1 (scale-part up-scale 0))))
    (unless (axis-hidden? across) (rule! axis-ink 0 zero 1 zero))
    (when (and scatter? (not (axis-hidden? up-a))) (rule! axis-ink 0 0 0 1))
    (gfx-set-smoothing! g 'smoothed)

    (for ([its (in-list groups)] [r (in-list rows)]) (paint-said! g c its r (if (and second (group-second? its)) (second-scale second) up-scale) x-scale count across place-of at f ink line))

    ;; the words along the axes: as many as there is room for
    (define (along-bottom! places all)
      (define-values (n wide) (values (length places) (if (null? all) 0 (min (* 9 size) (widest (if (> (length all) 300) (take all 300) all) f)))))
      (define step (/ (box-w plot) (max 1 n)))
      (define each (max 1 (exact-ceiling (/ (+ wide gap) step))))
      (for ([p (in-list places)] [s (in-list all)] [i (in-naturals)] #:when (zero? (modulo i each)))
        (centred! g s (car (if sideways? (at 0 p) (at p 0))) (+ (box-bottom plot) gap) (max size (- (* each step) gap)) f ink)))
    (define (up-side! places all right?)
      (define each (max 1 (exact-ceiling (/ (* 1.1 line) (/ (box-h plot) (max 1 (length places)))))))
      (for ([p (in-list places)] [s (in-list all)] [i (in-naturals)] #:when (zero? (modulo i each)))
        (define t (if right? s (fit-text s (max 1 (- left-room gap)) f)))
        (draw-label! g t (if right? (+ (box-right plot) gap) (- (box-x plot) gap (width-of t f))) (- (cdr (if sideways? (at p 0) (at 0 p))) (/ line 2)) f ink)))
    (define (parts-of scale) (map (lambda (t) (scale-part scale t)) (scale-ticks scale)))
    (define across-places (if scatter? (parts-of x-scale) (for/list ([i (in-range count)]) (place-of i))))
    (when (labels? across) ((if sideways? (lambda (p a) (up-side! p a #f)) along-bottom!) across-places across-words))
    (when (labels? up-a) (if sideways? (along-bottom! (parts-of up-scale) up-words) (up-side! (parts-of up-scale) up-words #f)))
    (when (and second (not sideways?) (labels? (first second))) (up-side! (parts-of (second-scale second)) (third second) #t))))
(define (second-scale s) (cadr s))

(define (filled s blanks) (if (eq? blanks 'zero) (for/vector ([v (in-vector (series-values s))]) (or v 0)) (series-values s)))
(define (scale-for a all lines zero? percent?)
  (define-values (least most) (values (apply min all) (apply max all)))
  (make-scale least (if percent? (max most (if (< least 0) 0 1)) most) (max 1 (min 12 lines)) #:zero? zero? #:log (axis-log a) #:backwards? (axis-backwards? a) #:step (axis-step a)
              #:low (or (axis-low a) (and percent? (if (< least 0) -1 0))) #:high (or (axis-high a) (and percent? 1))))

;; Where the bar of a series is along the axis, from and to.
(define ((bar-places its count across) i k)
  (define n (if (group-stacked its) 1 (max 1 (length (group-series its)))))
  (define overlap (if (group-stacked its) 0 (group-overlap its)))
  (define wide (/ 1 count (+ (- n (* (sub1 n) overlap)) (group-gap its))))
  (define from (+ (/ i count) (* wide (+ (/ (group-gap its) 2) (* (if (group-stacked its) 0 k) (- 1 overlap))))))
  (if (axis-backwards? across) (values (- 1 from wide) (- 1 from)) (values from (+ from wide))))
(define (inside v) (max 0 (min 1 v)))

(define (paint-bars! g its rows scale count across at)
  (define places (bar-places its count across))
  (for ([s (in-list (group-series its))] [r (in-list rows)] [k (in-naturals)])
    (for ([v (in-vector r)] [i (in-naturals)] #:when v)
      (define-values (a0 a1) (places i k))
      (define-values (p q) (values (at a0 (inside (scale-part scale (car v)))) (at a1 (inside (scale-part scale (cdr v))))))
      (define color (part-color s i))
      (define-values (w h) (values (abs (- (car q) (car p))) (abs (- (cdr q) (cdr p)))))
      (unless (or (eq? (hash-ref (series-parts s) i (series-fill s)) 'none) (clear? color) (= w 0) (= h 0))
        (fill-rect! g color (min (car p) (car q)) (min (cdr p) (cdr q)) w h)))))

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
      (define r (* unit 2.75))
      (define dot (path (slice 0 r 0 1)))
      (for ([p (in-list points)] [i (in-naturals)] #:when p) (fill-path! g (plain (hash-ref (series-parts s) i (series-mark-fill s))) dot (car p) (cdr p))))))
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
(define (paint-said! g c its rows scale x-scale count across place-of at f ink line)
  (define places (bar-places its count across))
  (define sideways? (group-sideways? its))
  (for ([s (in-list (group-series its))] [r (in-list rows)] [k (in-naturals)] #:when (and (pair? (series-said s)) (<= (vector-length r) most-labels)))
    (define points (if (eq? (group-kind its) 'bar) #f (points-of its s r scale x-scale place-of at)))
    (for ([v (in-vector r)] [i (in-naturals)] #:when v)
      (define said (words-at c s i (or (vector-ref (series-values s) i) 0) #f))
      (define wide (width-of said f))
      (cond
        [(string=? said "") (void)]
        [points (define p (list-ref points i)) (when p (draw-label! g said (- (car p) (/ wide 2)) (- (cdr p) (* 1.3 line)) f ink))]
        [else
         (define-values (a0 a1) (places i k))
         (define middle (/ (+ a0 a1) 2))
         (define-values (u0 u1) (values (inside (scale-part scale (car v))) (inside (scale-part scale (cdr v)))))
         (define in? (and (group-stacked its) #t))
         (define p (at middle (if in? (/ (+ u0 u1) 2) u1)))
         (define up? (>= u1 u0))
         (define color (if in? (if (dark? (part-color s i)) "#ffffff" "#000000") ink))
         (cond [in? (draw-label! g said (- (car p) (/ wide 2)) (- (cdr p) (/ line 2)) f color)]
               [sideways? (draw-label! g said (if up? (+ (car p) (/ line 4)) (- (car p) wide (/ line 4))) (- (cdr p) (/ line 2)) f color)]
               [else (draw-label! g said (- (car p) (/ wide 2)) (if up? (- (cdr p) line) (cdr p)) f color)])]))))
