#lang racket/base
;; Draws a slide of rackmac-slides whose frames look as rackmac-pptx/main.rkt says, in points from the slide's top left.
(require racket/contract/base racket/list
         (only-in "../rally/rally/draw.rkt" call-with-clip call-with-clip-path call-with-opacity call-with-transform draw-image! fill-path! fill-rect! gfx? gfx-backing-scale gfx-set-smoothing! linear-gradient path picture? picture-size radial-gradient render-picture)
         "chart-paint.rkt"
         (only-in "../rackmac-flow/main.rkt" para run cell-attrs cell-children cell-colspan cell-rowspan flow-doc-blocks inline-marks table? row-attrs row-cells table-attrs table-rows text-block-content text-block?)
         (only-in "../rackmac-pptx/main.rkt" paragraph-look-end) "../rackmac-slides/main.rkt" "../rackmac-slides/outline.rkt"
         "slide-text.rkt" "svg-pixels.rkt")
(provide
 (contract-out
  ;; width, height: of the slide. picture-of: a name and how wide it is drawn, in points -> the picture, or #f. find: as for draw-set-text!. hints?: whether a placeholder
  ;; that nobody filled in says so.
  [paint-slide! (->* (gfx? slide? real? real? #:picture-of (-> any/c real? (or/c #f picture?))) (#:find (or/c #f (-> string? list?)) #:hints? boolean?) void?)]
  [slide-picture-names (-> slide? list?)]
  [slide-link-at (-> slide? real? real? (or/c #f (cons/c (or/c string? symbol? list?) string?)))]      ; the link at a point of the slide: where it leads, and its words
  ;; How wide and high the words of a shape are, or one empty line where it has none: (cons width height), or #f for what has no room for words.
  [shape-words-extent (-> frame? (or/c #f (cons/c real? real?)))]
  ;; Of a frame that is a table: each cell, and where it is drawn on the slide.
  [table-cell-boxes (-> frame? (listof (cons/c any/c rect?)))]
  ;; A line of the program's own words, in the middle of so much room.
  [paint-words! (-> gfx? string? string? real? real? void?)]))

(define (paint-slide! g s width height #:picture-of picture-of #:find [find #f] #:hints? [hints? #f])
  (define attrs (slide-attrs s))
  (gfx-set-smoothing! g 'smoothed)
  (fill-rect! g "#ffffff" 0 0 width height)
  (define (ground! g) (guarded (lambda () (fill! g (hash-ref attrs 'background #f) (box-steps width height) 0 0 width height picture-of))))
  (ground! g)
  (for ([f (in-list (append (hash-ref attrs 'under '()) (slide-frames s)))])
    (guarded (lambda ()
               (define hint (and hints? (hash-ref (frame-attrs f) 'hint #f)))
               (define b (frame-box f))
               (if hint (paint-instead! g hint (rect-x b) (rect-y b) (rect-w b) (rect-h b)) (paint-frame! g f picture-of find ground!))))))

;; What cannot be drawn is left out, and the rest of the slide stays.
(define (guarded draw)
  (with-handlers ([exn:fail? (lambda (e) (log-warning "rackmac: a shape on a slide was not drawn: ~a" (exn-message e)))]) (draw)))

(define (slide-picture-names s)
  (define (in-fill v) (if (and (pair? v) (eq? (car v) 'picture)) (list (cadr v)) '()))
  (remove-duplicates
   (append (in-fill (hash-ref (slide-attrs s) 'background #f))
           (append* (for/list ([f (in-list (append (hash-ref (slide-attrs s) 'under '()) (slide-frames s)))])
                      (append (if (eq? (frame-kind f) 'image) (list (frame-content f)) '()) (in-fill (hash-ref (frame-attrs f) 'fill #f))))))))

;; ---- fills and lines --------------------------------------------------------------------------------

(define (box-steps w h) (list '(move 0 0) (list 'line w 0) (list 'line w h) (list 'line 0 h) '(close)))
(define sides '#(left top-left top top-right right bottom-right bottom bottom-left))
(define (fill! g fill steps x y w h picture-of [turn #f])
  (cond
    [(or (not fill) (null? steps)) (void)]
    [(string? fill) (fill-path! g fill (path steps) x y)]
    [else
     (case (car fill)
       [(linear) (fill-path! g (linear-gradient (third fill) #:from (vector-ref sides (modulo (inexact->exact (round (/ (second fill) 45))) 8))) (path steps) x y)]
       [(radial)
        ;; as far as the corner that is farthest
        (define middle (if (pair? (cddr fill)) (third fill) '(0.5 . 0.5)))
        (define (far part long) (* long (max part (- 1 part))))
        (define radius (/ (sqrt (+ (expt (far (car middle) w) 2) (expt (far (cdr middle) h) 2))) (max 1 w h)))
        (fill-path! g (radial-gradient (second fill) #:center middle #:radius (max 0.01 radius)) (path steps) x y)]
       [(picture) (draw-picture! g (second fill) (third fill) (if (pair? (cdddr fill)) (fourth fill) (hasheq)) steps turn x y w h picture-of)]
       [else (void)])]))

;; What draw draws, turned clockwise by so many degrees round the middle of a box, and mirrored before that.
(define (turned-in g x y w h draw degrees [flip-h? #f] [flip-v? #f])
  (call-with-transform g (+ x (/ w 2)) (+ y (/ h 2)) draw #:rotate degrees #:scale (cons (if flip-h? -1 1) (if flip-v? -1 1))))

;; A picture in a box of w by h: the whole of it, or repeated, turned, and only where the outline is.
(define (draw-picture! g name crop how steps turn x y w h picture-of)
  (define opacity (hash-ref how 'opacity 1))
  (define (all) (if (hash-ref how 'tile #f) (draw-tiles! g name how x y w h picture-of (and turn #t)) (draw-whole! g name crop how x y w h picture-of)))
  (define (its) (if (< opacity 1) (call-with-opacity g opacity x y w h all) (all)))
  (define (in-turn draw) (if turn (turned-in g x y w h draw (first turn) (second turn) (third turn)) (draw)))
  (cond
    [(not (or (null? steps) (upright-box? steps w h))) (call-with-clip-path g (path steps) x y (lambda () (in-turn its)))]
    ;; Rally cuts at the upright box round a turned one (rally #624), so that is cut at its outline
    [turn (in-turn (lambda () (call-with-clip-path g (path (box-steps w h)) x y its)))]
    [else (call-with-clip g x y w h its)]))
;; What the slide has behind everything, where an outline is.
(define (draw-ground! g ground! steps x y)
  (cond
    [(null? steps) (void)]
    [(and (= (length steps) 5) (eq? (car (third steps)) 'line) (upright-box? steps (second (third steps)) (third (third steps))))
     (call-with-clip g x y (second (third steps)) (third (third steps)) (lambda () (ground! g)))]
    [else (call-with-clip-path g (path steps) x y (lambda () (ground! g)))]))
(define (whole-up v) (max 1 (inexact->exact (ceiling (- v 1e-6)))))
(define (upright-box? steps w h)
  (and (= (length steps) 5)
       (for/and ([s (in-list steps)] [b (in-list (box-steps w h))]) (and (eq? (car s) (car b)) (andmap (lambda (p q) (< (abs (- p q)) 0.01)) (cdr s) (cdr b))))))

(define (draw-whole! g name crop how x y w h picture-of)
  (define-values (left top right bottom) (if crop (apply values (map (lambda (v) (max 0 (min 0.99 v))) crop)) (values 0 0 0 0)))
  (define-values (wide high) (values (max 0.01 (- 1 left right)) (max 0.01 (- 1 top bottom))))
  (define-values (l t r b) (apply values (hash-ref how 'into '(0 0 0 0))))
  (define-values (to-w to-h) (values (* w (max 0.01 (- 1 l r))) (* h (max 0.01 (- 1 t b)))))
  (define p (colored (picture-of name (/ to-w wide)) how))
  (cond
    [(not p) (fill-rect! g "#14000000" x y w h)]
    [else
     (define-values (pw ph) (picture-size p))
     (draw-image! g p (+ x (* l w)) (+ y (* t h)) #:part (list (* left pw) (* top ph) (* wide pw) (* high ph)) #:size (cons to-w to-h))]))

(define most-tiles 20000)
(define most-pixels 4000000)     ; of tiles that are turned together
;; turned?: whether it is drawn turned. Then the tiles are laid out on one picture, or a line would show between two.
(define (draw-tiles! g name how x y w h picture-of turned?)
  (cond
    [turned?
     (define-values (wide high) (values (whole-up w) (whole-up h)))
     (define scale (min (gfx-backing-scale g) (sqrt (/ most-pixels (* wide high)))))
     (draw-image! g (render-picture wide high #:scale scale (lambda (g) (lay-tiles! g name how 0 0 w h picture-of))) x y #:size (cons wide high))]
    [else (lay-tiles! g name how x y w h picture-of)]))
(define (lay-tiles! g name how x y w h picture-of)
  (define-values (move-x move-y wide high align) (apply values (hash-ref how 'tile)))
  ;; whole pixels, or a thin line would show between two
  (define scale (gfx-backing-scale g))
  (define (pixels v) (/ (max 1 (round (* v scale))) scale))
  (define-values (tw th) (values (pixels wide) (pixels high)))
  (define one (colored (picture-of name wide) how))
  ;; small ones are drawn beside each other once, and that is repeated
  (define (at-once v) (max 1 (quotient 256 (inexact->exact (round (* v scale))))))
  (define-values (across down) (values (at-once tw) (at-once th)))
  (define-values (block-w block-h) (values (* across tw) (* down th)))
  (define p
    (cond [(or (not one) (> (* (+ 2 (/ w block-w)) (+ 2 (/ h block-h))) most-tiles)) #f]
          [(= across down 1) one]
          [else
           (define-values (pw ph) (values (inexact->exact (round (* tw scale))) (inexact->exact (round (* th scale)))))
           (render-picture (* across pw) (* down ph) #:scale 1
                           (lambda (g) (for* ([i (in-range across)] [j (in-range down)]) (draw-image! g one (* i pw) (* j ph) #:size (cons pw ph)))))]))
  (define (first-one at move one room) (+ move (case at [(before) 0] [(after) (- room one)] [else (/ (- room one) 2)])))
  (define (start v one) (- v (* one (ceiling (/ v one)))))
  (cond
    [(not p) (fill-rect! g "#14000000" x y w h)]
    [else
     (define left (start (first-one (cond [(regexp-match? #rx"l" align) 'before] [(regexp-match? #rx"r$" align) 'after] [else 'middle]) move-x tw w) tw))
     (define top (start (first-one (cond [(regexp-match? #rx"^t" align) 'before] [(regexp-match? #rx"^b" align) 'after] [else 'middle]) move-y th h) th))
     (for* ([ty (in-range top h block-h)] [tx (in-range left w block-w)]) (draw-image! g p (+ x tx) (+ y ty) #:size (cons block-w block-h)))]))
(define (colored p how)
  (define (its key change) (lambda (p) (let ([v (and p (hash-ref how key #f))]) (if v (change p v) p))))
  ((compose1 (its 'colors (lambda (p two) (toned-picture p (first two) (second two))))
             (its 'levels (lambda (p levels) (leveled-picture p (car levels) (cdr levels))))
             (its 'clear cleared-picture))
   p))

(define (dashes-of name)
  (case name
    [(dash) '(4 3)] [(lgDash) '(8 3)] [(sysDash) '(3 1)] [(dot) '(1 3)] [(sysDot) '(1 1)] [(dashDot) '(4 3 1 3)] [(lgDashDot) '(8 3 1 3)]
    [(lgDashDotDot) '(8 3 1 3 1 3)] [(sysDashDot) '(3 1 1 1)] [(sysDashDotDot) '(3 1 1 1 1 1)] [else '()]))
(define (line! g line steps x y)
  (when (and line (pair? steps))
    (define drawn (line-steps steps (vector-ref line 0) #:dashes (dashes-of (vector-ref line 2)) #:head? (vector-ref line 3) #:tail? (vector-ref line 4)))
    (when (pair? drawn) (fill-path! g (vector-ref line 1) (path drawn) x y))))

;; ---- frames -----------------------------------------------------------------------------------------

(define (paint-frame! g f picture-of find ground!)
  (define attrs (frame-attrs f))
  (define (its key [usual #f]) (hash-ref attrs key usual))
  (define-values (x y w h) (let ([b (frame-box f)]) (values (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
  (define steps (its 'outline '()))
  (cond
    [(its 'chart) (paint-chart! g (its 'chart) x y w h)]
    [(its 'instead) (paint-instead! g (its 'instead) x y w h)]
    [(eq? (frame-kind f) 'table) (paint-table! g (first (flow-doc-blocks (frame-content f))) x y find)]
    [else
     (if (equal? (its 'fill) '(ground)) (draw-ground! g ground! steps x y) (fill! g (its 'fill) steps x y w h picture-of (its 'turn)))
     (when (eq? (frame-kind f) 'image) (draw-picture! g (frame-content f) (its 'crop) (its 'how (hasheq)) steps (its 'turn) x y w h picture-of))
     (line! g (its 'line) steps x y)
     (for ([p (in-list (texts-of f))]) (draw-placed! g p find))]))

;; ---- where words are --------------------------------------------------------------------------------

;; A text, and where it is drawn in a room of w by h at x, y: from `top` on, its lines or its first column so wide. turn: how far the room is turned round its middle, clockwise, or #f.
(struct placed (text x y w h top wide turn))
(define (draw-placed! g p find)
  (define-values (x y w h) (values (placed-x p) (placed-y p) (placed-w p) (placed-h p)))
  (define (draw) (draw-set-text! g (placed-text p) x (placed-top p) (placed-wide p) #:find find))
  (if (placed-turn p) (turned-in g x y w h draw (placed-turn p)) (draw)))
(define (link-placed p px py)
  (define-values (x y w h) (values (placed-x p) (placed-y p) (placed-w p) (placed-h p)))
  (define-values (cx cy) (values (+ x (/ w 2)) (+ y (/ h 2))))
  ;; the point as it is before the turn
  (define back (* (or (placed-turn p) 0) -1/180 3.141592653589793))
  (define-values (dx dy) (values (- px cx) (- py cy)))
  (link-in-text (placed-text p) x (placed-top p) (placed-wide p) (+ cx (- (* dx (cos back)) (* dy (sin back)))) (+ cy (* dx (sin back)) (* dy (cos back)))))
(define (top-of t attrs y h)
  (define free (- h (set-text-height t)))
  (+ y (case (hash-ref attrs 'anchor 'top) [(middle) (/ free 2)] [(bottom) free] [else 0])))
(define (texts-of f)
  (define-values (attrs box) (values (frame-attrs f) (frame-box f)))
  (cond [(or (hash-ref attrs 'chart #f) (hash-ref attrs 'instead #f)) '()]
        [(eq? (frame-kind f) 'table) (cell-texts (laid-table (first (flow-doc-blocks (frame-content f)))) (rect-x box) (rect-y box))]
        [(and (text-frame? f) (hash-ref attrs 'text-box #f)) (list (shape-text (flow-doc-blocks (frame-content f)) attrs (rect-x box) (rect-y box)))]
        [else '()]))
;; What is drawn last is on top.
(define (slide-link-at s x y)
  (for/or ([f (in-list (reverse (append (hash-ref (slide-attrs s) 'under '()) (slide-frames s))))])
    (define-values (its box) (values (hash-ref (frame-attrs f) 'link #f) (frame-box f)))
    (or (and (has-link? f) (for/or ([p (in-list (texts-of f))]) (link-placed p x y)))
        (and its (<= 0 (- x (rect-x box)) (rect-w box)) (<= 0 (- y (rect-y box)) (rect-h box)) (cons its "")))))
(define (has-link? f)
  (define (in? b)
    (cond [(text-block? b) (for/or ([i (in-list (text-block-content b))]) (hash-ref (inline-marks i) 'link #f))]
          [(table? b) (for*/or ([r (in-list (table-rows b))] [c (in-list (row-cells r))] [k (in-list (cell-children c))]) (in? k))]
          [else #f]))
  (and (or (text-frame? f) (eq? (frame-kind f) 'table)) (ormap in? (flow-doc-blocks (frame-content f)))))

;; A paragraph of the program's own words.
(define (plain-line words [size 12.0] [color "#606060"])
  (para 0 (hasheq 'align 'center 'size size) 'body (list (run words (hasheq 'size size 'color color)))))
(define (paint-words! g words color w h)
  (define t (set-blocks (list (plain-line words 20.0 color)) #:room w))
  (draw-set-text! g t 0 (/ (- h (set-text-height t)) 2) w))
(define (paint-instead! g words x y w h)
  (define steps (box-steps w h))
  (fill-path! g "#0d000000" (path steps) x y)
  (line! g (vector 1 "#80808080" 'dash #f #f) steps x y)
  (define t (set-blocks (list (plain-line words)) #:room (max 1 (- w 8))))
  (when (<= (set-text-height t) h) (draw-set-text! g t (+ x 4) (+ y (/ (- h (set-text-height t)) 2)) (max 1 (- w 8)))))

(define smallest 0.7)      ; that a text is made to fit, beyond what the file says
(define (shape-text blocks attrs x y)
  (define-values (bx by bw bh) (apply values (hash-ref attrs 'text-box)))
  (define fit (hash-ref attrs 'fit (vector 1.0 0.0 #f)))
  (define-values (count gap) (let ([columns (hash-ref attrs 'columns #f)]) (if columns (values (car columns) (cdr columns)) (values 1 0))))
  (define wide (max 1 (/ (- bw (* gap (sub1 count))) count)))        ; of a column
  (define room (and (or (> count 1) (hash-ref attrs 'wrap? #t)) wide))
  ;; lines without words at the end may hang out, so they make nothing smaller
  (define with-words (let ([its (dropf-right blocks (lambda (b) (and (text-block? b) (null? (text-block-content b)))))]) (if (null? its) blocks its)))
  (define (set-at part [blocks with-words])
    (define all (set-blocks blocks #:room room #:size (* part (vector-ref fit 0)) #:less (vector-ref fit 1)))
    (if (= count 1) all (in-columns all count #:high bh #:step (+ wide gap))))
  ;; another computer's fonts may be wider than those that PowerPoint made it fit with. A box that grows with its words is not as high as PowerPoint will
  ;; make it when they were typed here.
  (define least (if (eq? (vector-ref fit 2) 'grows) 0.9 smallest))
  (define t
    (let smaller ([part 1.0] [t (set-at 1.0)])
      (cond [(and (vector-ref fit 2) (> (set-text-height t) (* 1.02 bh)) (> part least)) (let ([next (* 0.95 part)]) (smaller next (set-at next)))]
            [(eq? with-words blocks) t]
            [else (set-at part blocks)])))
  (placed t (+ x bx) (+ y by) bw bh (top-of t attrs (+ y by) bh) wide (hash-ref attrs 'text-turn #f)))

(define (shape-words-extent f)
  (define attrs (frame-attrs f))
  (define room (hash-ref attrs 'text-box #f))
  (cond
    [(not room) #f]
    [else
     (define blocks (flow-doc-blocks (frame-content f)))
     (define looks (hash-ref attrs 'looks '()))
     (define its (if (null? blocks) (list (para 0 (hasheq 'size (if (pair? looks) (hash-ref (paragraph-look-end (car looks)) 'size 18.0) 18.0)) 'body '())) blocks))
     (define fit (hash-ref attrs 'fit (vector 1.0 0.0 #f)))
     (define t (set-blocks its #:room (and (hash-ref attrs 'wrap? #t) (max 1 (third room))) #:size (vector-ref fit 0) #:less (vector-ref fit 1)))
     (cons (set-text-width t) (set-text-height t))]))

;; ---- tables -----------------------------------------------------------------------------------------

;; Where each cell is, from the table's top left: (vector cell its-text x y width height).
(define (laid-table t)
  (define widths (list->vector (hash-ref (table-attrs t) 'widths '())))
  (define columns (vector-length widths))
  (define (across from count) (for/sum ([i (in-range (min from columns) (min columns (+ from count)))]) (vector-ref widths i)))
  (define heights (for/vector ([r (in-list (table-rows t))]) (hash-ref (row-attrs r) 'height 0)))
  (define rows (vector-length heights))
  (define (down from count) (for/sum ([i (in-range from (min rows (+ from count)))]) (vector-ref heights i)))
  ;; each cell: (vector cell row its-text x width)
  (define cells
    (for*/list ([(r i) (in-indexed (table-rows t))] [c (in-list (row-cells r))])
      (define column (hash-ref (cell-attrs c) 'column 0))
      (define wide (across column (cell-colspan c)))
      (define insets (hash-ref (cell-attrs c) 'insets '(7.2 3.6 7.2 3.6)))
      ;; the lines of words that stand on their side are as long as the row is high
      (define room (if (on-side? c) (- (down i (cell-rowspan c)) (second insets) (fourth insets)) (- wide (first insets) (third insets))))
      (vector c i (set-blocks (cell-children c) #:room (if (on-side? c) (and (> room 1) room) (max 1 room))) (across 0 column) wide)))
  ;; a row grows with its text; one that a cell goes on into takes what the rows above have no room for
  (for ([c (in-list (sort cells < #:key (lambda (c) (cell-rowspan (vector-ref c 0)))))])
    (define span (cell-rowspan (vector-ref c 0)))
    (define insets (hash-ref (cell-attrs (vector-ref c 0)) 'insets '(7.2 3.6 7.2 3.6)))
    (define missing (- (+ ((if (on-side? (vector-ref c 0)) set-text-width set-text-height) (vector-ref c 2)) (second insets) (fourth insets)) (down (vector-ref c 1) span)))
    (when (positive? missing)
      (define last-row (sub1 (min rows (+ (vector-ref c 1) span))))
      (vector-set! heights last-row (+ missing (vector-ref heights last-row)))))
  (for/list ([c (in-list cells)])
    (vector (vector-ref c 0) (vector-ref c 2) (vector-ref c 3) (down 0 (vector-ref c 1)) (vector-ref c 4) (down (vector-ref c 1) (cell-rowspan (vector-ref c 0))))))
(define (on-side? c) (hash-ref (cell-attrs c) 'text-turn #f))
(define (table-cell-boxes f)
  (for/list ([c (in-list (laid-table (first (flow-doc-blocks (frame-content f)))))])
    (cons (vector-ref c 0) (rect (+ (rect-x (frame-box f)) (vector-ref c 2)) (+ (rect-y (frame-box f)) (vector-ref c 3)) (vector-ref c 4) (vector-ref c 5)))))

(define (cell-texts cells x y)
  (for/list ([its (in-list cells)])
    (define-values (c t cell-x cell-y w h) (vector->values its))
    (define-values (left top right bottom) (apply values (hash-ref (cell-attrs c) 'insets '(7.2 3.6 7.2 3.6))))
    (define-values (its-w its-h) (values (max 1 (- w left right)) (- h top bottom)))
    (define turn (on-side? c))
    ;; the room of words that stand on their side, before they are turned round its middle
    (define-values (wide high) (if turn (values (max 1 its-h) its-w) (values its-w its-h)))
    (define-values (from-x from-y) (values (+ x cell-x left (/ (- its-w wide) 2)) (+ y cell-y top (/ (- its-h high) 2))))
    (placed t from-x from-y wide high (top-of t (cell-attrs c) from-y high) wide turn)))
(define (paint-table! g t x y find)
  (define cells (laid-table t))
  (define (each draw)
    (for ([c (in-list cells)]) (draw (vector-ref c 0) (vector-ref c 1) (+ x (vector-ref c 2)) (+ y (vector-ref c 3)) (vector-ref c 4) (vector-ref c 5))))
  (each (lambda (c _t x y w h)
          (define fill (hash-ref (cell-attrs c) 'fill #f))
          (unless (and (pair? fill) (eq? (car fill) 'picture)) (when (or (string? fill) (pair? fill)) (fill! g fill (box-steps w h) x y w h (lambda _ #f))))))
  (for ([p (in-list (cell-texts cells x y))]) (draw-placed! g p find))
  (each (lambda (c _t x y w h)
          (define lines (hash-ref (cell-attrs c) 'lines #f))
          (when lines
            (for ([l (in-vector lines)] [ends (in-list (list (list 0 0 0 h) (list 0 0 w 0) (list w 0 w h) (list 0 h w h)))])
              (define ink (and l (plain-ink (vector-ref l 1))))
              (when ink
                (line! g (vector (max 0.25 (or (vector-ref l 0) 1)) ink (vector-ref l 2) #f #f)
                       (list (list 'move (first ends) (second ends)) (list 'line (third ends) (fourth ends))) x y)))))))
(define (plain-ink v)
  (cond [(string? v) v] [(and (pair? v) (eq? (car v) 'linear)) (cdar (third v))] [(and (pair? v) (eq? (car v) 'radial)) (cdar (second v))] [else #f]))
