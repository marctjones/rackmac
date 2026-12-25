#lang racket/base
;; Draws a slide of rackmac-slides whose frames look as rackmac-pptx/main.rkt says, in points from the slide's top left.
(require racket/contract/base racket/list
         (only-in "../rally/rally/draw.rkt" draw-image! fill-path! fill-rect! gfx? gfx-set-smoothing! linear-gradient path picture? picture-size radial-gradient)
         "chart-paint.rkt"
         (only-in "../rackmac-flow/main.rkt" para run cell-attrs cell-children cell-colspan cell-rowspan flow-doc-blocks row-attrs row-cells table-attrs table-rows)
         "../rackmac-slides/main.rkt" "../rackmac-slides/outline.rkt" "slide-text.rkt")
(provide
 (contract-out
  ;; width, height: of the slide. picture-of: a name and how wide it is drawn, in points -> the picture, or #f. find: as for draw-set-text!. hints?: whether a placeholder
  ;; that nobody filled in says so.
  [paint-slide! (->* (gfx? slide? real? real? #:picture-of (-> any/c real? (or/c #f picture?))) (#:find (or/c #f (-> string? list?)) #:hints? boolean?) void?)]
  [slide-picture-names (-> slide? list?)]
  ;; Of a frame that is a table: each cell, and where it is drawn on the slide.
  [table-cell-boxes (-> frame? (listof (cons/c any/c rect?)))]
  ;; A line of the program's own words, in the middle of so much room.
  [paint-words! (-> gfx? string? string? real? real? void?)]))

(define (paint-slide! g s width height #:picture-of picture-of #:find [find #f] #:hints? [hints? #f])
  (define attrs (slide-attrs s))
  (gfx-set-smoothing! g 'smoothed)
  (fill-rect! g "#ffffff" 0 0 width height)
  (guarded (lambda () (fill! g (hash-ref attrs 'background #f) (box-steps width height) 0 0 width height picture-of)))
  (for ([f (in-list (append (hash-ref attrs 'under '()) (slide-frames s)))])
    (guarded (lambda ()
               (define hint (and hints? (hash-ref (frame-attrs f) 'hint #f)))
               (define b (frame-box f))
               (if hint (paint-instead! g hint (rect-x b) (rect-y b) (rect-w b) (rect-h b)) (paint-frame! g f picture-of find))))))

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
(define (fill! g fill steps x y w h picture-of)
  (cond
    [(or (not fill) (null? steps)) (void)]
    [(string? fill) (fill-path! g fill (path steps) x y)]
    [else
     (case (car fill)
       [(linear) (fill-path! g (linear-gradient (third fill) #:from (vector-ref sides (modulo (inexact->exact (round (/ (second fill) 45))) 8))) (path steps) x y)]
       [(radial) (fill-path! g (radial-gradient (second fill)) (path steps) x y)]
       [(picture) (draw-cropped! g (second fill) (third fill) x y w h picture-of)]
       [else (void)])]))

(define (draw-cropped! g name crop x y w h picture-of)
  (define-values (left top right bottom) (if crop (apply values (map (lambda (v) (max 0 (min 0.99 v))) crop)) (values 0 0 0 0)))
  (define-values (wide high) (values (max 0.01 (- 1 left right)) (max 0.01 (- 1 top bottom))))
  (define p (picture-of name (/ w wide)))
  (cond
    [(not p) (fill-rect! g "#14000000" x y w h)]
    [else
     (define-values (pw ph) (picture-size p))
     (draw-image! g p x y #:part (list (* left pw) (* top ph) (* wide pw) (* high ph)) #:size (cons w h))]))

(define (dashes-of name)
  (case name
    [(dash) '(4 3)] [(lgDash) '(8 3)] [(sysDash) '(3 1)] [(dot) '(1 3)] [(sysDot) '(1 1)] [(dashDot) '(4 3 1 3)] [(lgDashDot) '(8 3 1 3)]
    [(lgDashDotDot) '(8 3 1 3 1 3)] [(sysDashDot) '(3 1 1 1)] [(sysDashDotDot) '(3 1 1 1 1 1)] [else '()]))
(define (line! g line steps x y)
  (when (and line (pair? steps))
    (define drawn (line-steps steps (vector-ref line 0) #:dashes (dashes-of (vector-ref line 2)) #:head? (vector-ref line 3) #:tail? (vector-ref line 4)))
    (when (pair? drawn) (fill-path! g (vector-ref line 1) (path drawn) x y))))

;; ---- frames -----------------------------------------------------------------------------------------

(define (paint-frame! g f picture-of find)
  (define attrs (frame-attrs f))
  (define (its key [usual #f]) (hash-ref attrs key usual))
  (define-values (x y w h) (let ([b (frame-box f)]) (values (rect-x b) (rect-y b) (rect-w b) (rect-h b))))
  (define steps (its 'outline '()))
  (cond
    [(its 'chart) (paint-chart! g (its 'chart) x y w h)]
    [(its 'instead) (paint-instead! g (its 'instead) x y w h)]
    [(eq? (frame-kind f) 'table) (paint-table! g (first (flow-doc-blocks (frame-content f))) x y find)]
    [else
     (fill! g (its 'fill) steps x y w h picture-of)
     (when (eq? (frame-kind f) 'image) (draw-cropped! g (frame-content f) (its 'crop) x y w h picture-of))
     (line! g (its 'line) steps x y)
     (when (and (text-frame? f) (its 'text-box)) (paint-text! g (flow-doc-blocks (frame-content f)) attrs x y find))]))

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
(define (paint-text! g blocks attrs x y find)
  (define-values (bx by bw bh) (apply values (hash-ref attrs 'text-box)))
  (define fit (hash-ref attrs 'fit (vector 1.0 0.0 #f)))
  (define room (and (hash-ref attrs 'wrap? #t) bw))
  (define (set-at part) (set-blocks blocks #:room room #:size (* part (vector-ref fit 0)) #:less (vector-ref fit 1)))
  ;; another computer's fonts may be wider than those that PowerPoint made it fit with. A box that grows with its words is not as high as PowerPoint will
  ;; make it when they were typed here.
  (define least (if (eq? (vector-ref fit 2) 'grows) 0.9 smallest))
  (define t
    (let smaller ([part 1.0] [t (set-at 1.0)])
      (if (and (vector-ref fit 2) (> (set-text-height t) (* 1.02 bh)) (> part least)) (let ([next (* 0.95 part)]) (smaller next (set-at next))) t)))
  (define free (- bh (set-text-height t)))
  (draw-set-text! g t (+ x bx) (+ y by (case (hash-ref attrs 'anchor 'top) [(middle) (/ free 2)] [(bottom) free] [else 0])) bw #:find find))

;; ---- tables -----------------------------------------------------------------------------------------

;; Where each cell is, from the table's top left: (vector cell its-text x y width height).
(define (laid-table t)
  (define widths (list->vector (hash-ref (table-attrs t) 'widths '())))
  (define columns (vector-length widths))
  (define (across from count) (for/sum ([i (in-range (min from columns) (min columns (+ from count)))]) (vector-ref widths i)))
  ;; each cell: (vector cell row its-text x width)
  (define cells
    (for*/list ([(r i) (in-indexed (table-rows t))] [c (in-list (row-cells r))])
      (define column (hash-ref (cell-attrs c) 'column 0))
      (define wide (across column (cell-colspan c)))
      (define insets (hash-ref (cell-attrs c) 'insets '(7.2 3.6 7.2 3.6)))
      (vector c i (set-blocks (cell-children c) #:room (max 1 (- wide (first insets) (third insets)))) (across 0 column) wide)))
  (define heights (for/vector ([r (in-list (table-rows t))]) (hash-ref (row-attrs r) 'height 0)))
  (define rows (vector-length heights))
  (define (down from count) (for/sum ([i (in-range from (min rows (+ from count)))]) (vector-ref heights i)))
  ;; a row grows with its text; one that a cell goes on into takes what the rows above have no room for
  (for ([c (in-list (sort cells < #:key (lambda (c) (cell-rowspan (vector-ref c 0)))))])
    (define span (cell-rowspan (vector-ref c 0)))
    (define insets (hash-ref (cell-attrs (vector-ref c 0)) 'insets '(7.2 3.6 7.2 3.6)))
    (define missing (- (+ (set-text-height (vector-ref c 2)) (second insets) (fourth insets)) (down (vector-ref c 1) span)))
    (when (positive? missing)
      (define last-row (sub1 (min rows (+ (vector-ref c 1) span))))
      (vector-set! heights last-row (+ missing (vector-ref heights last-row)))))
  (for/list ([c (in-list cells)])
    (vector (vector-ref c 0) (vector-ref c 2) (vector-ref c 3) (down 0 (vector-ref c 1)) (vector-ref c 4) (down (vector-ref c 1) (cell-rowspan (vector-ref c 0))))))
(define (table-cell-boxes f)
  (for/list ([c (in-list (laid-table (first (flow-doc-blocks (frame-content f)))))])
    (cons (vector-ref c 0) (rect (+ (rect-x (frame-box f)) (vector-ref c 2)) (+ (rect-y (frame-box f)) (vector-ref c 3)) (vector-ref c 4) (vector-ref c 5)))))

(define (paint-table! g t x y find)
  (define cells (laid-table t))
  (define (each draw)
    (for ([c (in-list cells)]) (draw (vector-ref c 0) (vector-ref c 1) (+ x (vector-ref c 2)) (+ y (vector-ref c 3)) (vector-ref c 4) (vector-ref c 5))))
  (each (lambda (c _t x y w h)
          (define fill (hash-ref (cell-attrs c) 'fill #f))
          (unless (and (pair? fill) (eq? (car fill) 'picture)) (when (or (string? fill) (pair? fill)) (fill! g fill (box-steps w h) x y w h (lambda _ #f))))))
  (each (lambda (c t x y w h)
          (define-values (left top right bottom) (apply values (hash-ref (cell-attrs c) 'insets '(7.2 3.6 7.2 3.6))))
          (define free (- h top bottom (set-text-height t)))
          (draw-set-text! g t (+ x left) (+ y top (case (hash-ref (cell-attrs c) 'anchor 'top) [(middle) (/ free 2)] [(bottom) free] [else 0]))
                          (max 1 (- w left right)) #:find find)))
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
