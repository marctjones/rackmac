#lang racket/base
;; A diagram in a note (rackmac #749): a block of code that is called mermaid and is a simple flowchart shows as a drawing of boxes and arrows. One that
;; has anything that rackmac-markdown/flowchart.rkt does not read stays the code it is, so nobody takes half a diagram for all of it.
(require racket/contract/base racket/list racket/string
         (only-in "../rally/rally/draw.rkt" draw-label! fill-path! fill-rect! fill-rounded-rect! font gfx? path size stroke-line! stroke-rounded-rect! text-size)
         (only-in "../rally/rally/element.rkt" constraints-max-w define-element element-ancestors element-data element-type? event-type
                  look-properties pointer-event-button pointer-event? properties property semantics)
         (only-in "../rally/rally/editor.rkt" text-view-select! text-view?)
         (prefix-in md: "../rackmac-markdown/main.rkt") "../rackmac-markdown/flowchart.rkt" (only-in "markdown-chart.rkt" closed-block-of?))
(provide (contract-out
          [diagram-of (-> string? md:block? (or/c #f flowchart?))]     ; the note's text and one of its blocks
          ;; For what is not a window: how large one is there, drawing it so wide, and what it shows in words.
          [diagram-extent (-> flowchart? (values real? real?))]
          [draw-diagram! (-> gfx? flowchart? (>/c 0) any)]
          [diagram-says (-> flowchart? string?)]
          [diagram-in-text-type element-type?]
          [diagram-in-text? (-> any/c boolean?)]))

(define (diagram-of text b)
  (and (closed-block-of? b "mermaid")
       (read-flowchart (string-join (for/list ([l (in-list (md:code-block-lines b))]) (substring text (first l) (second l))) "\n"))))

(define words-size 13)
(define (words-font scale) (font #:size (* scale words-size)))
(define-values (paper ink line-color box-fill box-line) (values "#ffffff" "#202020" "#5a5a5a" "#eaf1fb" "#4472c4"))
(define (lines-of s) (string-split s "\n" #:trim? #f))
(define ((size-in f) s)
  (for/fold ([w 0] [h 0]) ([l (in-list (lines-of s))])
    (define-values (its high) (text-size (if (string=? l "") " " l) f))
    (values (max w its) (+ h high))))

(define (laid-out f) (lay-out-flowchart f (size-in (words-font 1))))
(define (diagram-extent f) (let ([d (laid-out f)]) (values (drawing-w d) (drawing-h d))))
(define (diagram-says f) (flowchart-words f))
(define (draw-diagram! g f w) (draw-whole! g (laid-out f) w))
;; The drawing of what is shown now: measured once for each flowchart.
(define (its-drawing el)
  (define f (property el 'flowchart))
  (define kept (hash-ref (element-data el) 'drawing #f))
  (cond [(and kept (eq? (car kept) f)) (cdr kept)]
        [else (define d (laid-out f))
              (hash-set! (element-data el) 'drawing (cons f d))
              d]))
(define (scale-for d most) (min 1 (/ (max 1 most) (drawing-w d))))      ; a wide one is made smaller, and none larger

(define (centred! g s x y f)
  (define-values (_w h) ((size-in f) s))
  (for/fold ([y (- y (/ h 2))] #:result (void)) ([l (in-list (lines-of s))])
    (define-values (w high) (text-size (if (string=? l "") " " l) f))
    (draw-label! g l (- x (/ w 2)) y f ink)
    (+ y high)))

(define (draw-node! g p f)
  (define n (placed-node p))
  (define-values (x y w h) (values (placed-x p) (placed-y p) (placed-w p) (placed-h p)))
  (define-values (left top) (values (- x (/ w 2)) (- y (/ h 2))))
  (define (rounded! r)
    (fill-rounded-rect! g box-fill left top w h r)
    (stroke-rounded-rect! g box-line 1.25 left top w h r))
  (case (node-shape n)
    [(diamond)
     (define corners (list (cons x top) (cons (+ left w) y) (cons x (+ top h)) (cons left y)))
     (fill-path! g box-fill (path (append (list (list 'move (car (first corners)) (cdr (first corners)))) (for/list ([c (in-list (rest corners))]) (list 'line (car c) (cdr c))) '((close)))) 0 0)
     (for ([a (in-list corners)] [b (in-list (append (rest corners) (list (first corners))))]) (stroke-line! g box-line 1.25 (car a) (cdr a) (car b) (cdr b)))]
    [(circle stadium) (rounded! (/ (min w h) 2))]
    [(round) (rounded! 8)]
    [else (rounded! 1)])
  (centred! g (node-words n) x y f))

(define (draw-route! g r)
  (define e (route-edge r))
  (define points (route-points r))
  (define wide (if (eq? (edge-line e) 'thick) 2.75 1.25))
  (for ([a (in-list points)] [b (in-list (rest points))])
    (if (eq? (edge-line e) 'dotted) (dotted! g a b) (stroke-line! g line-color wide (car a) (cdr a) (car b) (cdr b))))
  (when (edge-arrow? e) (arrow! g (last (drop-right points 1)) (last points))))
(define (toward a b)       ; one step from a to b, and how far it is
  (define-values (dx dy) (values (- (car b) (car a)) (- (cdr b) (cdr a))))
  (define far (max 1e-6 (sqrt (+ (* dx dx) (* dy dy)))))
  (values (/ dx far) (/ dy far) far))
(define (dotted! g a b)
  (define-values (dx dy far) (toward a b))
  (for ([at (in-range 0 far 7)])
    (define end (min far (+ at 4)))
    (stroke-line! g line-color 1.25 (+ (car a) (* at dx)) (+ (cdr a) (* at dy)) (+ (car a) (* end dx)) (+ (cdr a) (* end dy)))))
(define (arrow! g a tip)
  (define-values (dx dy _far) (toward a tip))
  (define (side s) (list 'line (+ (car tip) (* -9 dx) (* s 4 dy)) (+ (cdr tip) (* -9 dy) (* s -4 dx))))
  (fill-path! g line-color (path (list (list 'move (car tip) (cdr tip)) (side 1) (side -1) '(close))) 0 0))
;; In the middle of its line, on paper so that the line does not cross them.
(define (draw-words! g r f)
  (define s (edge-words (route-edge r)))
  (when s
    (define points (route-points r))
    (define i (quotient (sub1 (length points)) 2))
    (define-values (a b) (values (list-ref points i) (list-ref points (add1 i))))
    (define-values (x y) (values (/ (+ (car a) (car b)) 2) (/ (+ (cdr a) (cdr b)) 2)))
    (define-values (w h) ((size-in f) s))
    (fill-rect! g paper (- x (/ w 2) 3) (- y (/ h 2)) (+ w 6) h)
    (centred! g s x y f)))

;; Rally draws nothing at another size, so the places are made smaller, and the words are drawn in a smaller font.
(define (scaled d k)
  (struct-copy drawing d
               [nodes (for/list ([p (in-list (drawing-nodes d))]) (placed (placed-node p) (* k (placed-x p)) (* k (placed-y p)) (* k (placed-w p)) (* k (placed-h p))))]
               [routes (for/list ([r (in-list (drawing-routes d))])
                         (route (route-edge r) (for/list ([p (in-list (route-points r))]) (cons (* k (car p)) (* k (cdr p))))))]))
(define (paint el g w h)
  (fill-rect! g paper 0 0 w h)
  (stroke-rounded-rect! g "#d0d0d0" 1 0.5 0.5 (max 0 (- w 1)) (max 0 (- h 1)) 3)
  (draw-whole! g (its-drawing el) w))
(define (draw-whole! g whole w)
  (define k (scale-for whole w))
  (define d (if (= k 1) whole (scaled whole k)))
  (define f (words-font k))
  (for ([r (in-list (drawing-routes d))]) (draw-route! g r))
  (for ([p (in-list (drawing-nodes d))]) (draw-node! g p f))
  (for ([r (in-list (drawing-routes d))]) (draw-words! g r f)))

(define-element diagram-in-text
  #:properties (append look-properties (properties [flowchart #f measure paint accessibility #:contract (or/c #f flowchart?)]))
  #:intrinsic (lambda (el) (let ([d (its-drawing el)]) (size (drawing-w d) (drawing-h d))))
  #:layout (lambda (el c)
             (define d (its-drawing el))
             (define scale (scale-for d (constraints-max-w c)))
             (size (* scale (drawing-w d)) (* scale (drawing-h d))))
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  ;; a click puts the caret after it
  #:on-event (lambda (el e)
               (and (pointer-event? e) (eq? (event-type e) 'click) (eq? (pointer-event-button e) 'left)
                    (let ([text (findf text-view? (element-ancestors el))] [range (hash-ref (element-data el) 'text-range #f)])
                      (when (and text range) (text-view-select! text (cdr range) (cdr range)))
                      #t)))
  #:semantics (lambda (el) (semantics #:role 'image #:name (flowchart-words (property el 'flowchart)))))
