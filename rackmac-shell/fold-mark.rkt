#lang racket/base
;; The triangle beside a heading, which collapses what is under it and shows it again (rackmac #963). It shows while the pointer is in the heading's row, in the margin
;; before the text. It lies round the editor, which is a part's and may be another one, as links do (link-layer.rkt), so every editor with a text view has it.
(require racket/contract/base racket/list
         (only-in "../rally/rally/main.rkt" set-property!)
         (only-in "../rally/rally/element.rkt" constraints define-element element-absolute-bounds element-children element-data element-parent element-root-of element-theme element? event-type event-x
                  event-y intrinsic-size invalidate! layout-child! place-child! pointer-event-button pointer-event? properties property root-add-frame-hook!
                  root-remove-frame-hook! run-callback! semantics
                  size takes/c theme-color)
         (only-in "../rally/rally/draw.rkt" fill-path! path rect-h rect-w rect-x rect-y)
         (only-in "../rally/rally/editor.rkt" text-view-position-at text-view-range-rects text-view?))
(provide fold-layer fold-mark fold-mark?)

(define room 8)      ; pixels: what every text view leaves free before its text

;; text-element: that of the editor there now. heading-at: a place in the text -> (list start end collapsed?) of the heading in whose line it is, when something is under it, or #f.
;; on-toggle: is given the start of the heading whose triangle was clicked.
(define-element fold-layer
  #:properties (properties [text-element #f #:contract (or/c #f element?)]
                           [heading-at void #:contract (takes/c (-> exact-nonnegative-integer? any/c))]
                           [on-toggle #f #:contract (or/c #f (takes/c (-> exact-nonnegative-integer? any)))])
  #:intrinsic (lambda (el) (intrinsic-size (first (element-children el))))
  #:layout (lambda (el c)
             (define-values (inside mark) (values (first (element-children el)) (second (element-children el))))
             (define its (layout-child! inside c))
             (place-child! inside 0 0)
             (define at (shown el))
             (when at
               (layout-child! mark (constraints room room (third at) (third at)))
               (place-child! mark (first at) (second at)))
             its)
  #:on-event (lambda (el e)
               (case (and (pointer-event? e) (event-type e))
                 [(pointer-move) (show! el (heading-under el e))]
                 [(pointer-leave) (show! el #f)])
               #f))

(define-element fold-mark
  #:properties (properties [collapsed? #f paint accessibility #:contract boolean?])
  #:intrinsic (lambda (_el) (size room 0))
  #:hit (lambda (el _x _y) (and (now (element-parent el)) #t))
  #:paint (lambda (el g w h)
            (fill-path! g (theme-color (element-theme el) 'text-2) (if (property el 'collapsed?) closed open) (/ (- w 7) 2) (/ (- h 7) 2)))
  #:on-event (lambda (el e)
               (case (and (pointer-event? e) (eq? (pointer-event-button e) 'left) (event-type e))
                 [(pointer-down) #t]
                 [(click)
                  (define layer (element-parent el))
                  (define heading (now layer))
                  (when heading (run-callback! layer 'on-toggle (car heading)))
                  #t]
                 [else #f]))
  #:semantics (lambda (el) (semantics #:role 'button #:name (if (property el 'collapsed?) "Expand this section" "Collapse this section"))))
(define closed (path '((move 1.5 0) (line 6.5 3.5) (line 1.5 7) (close))))
(define open (path '((move 0 1) (line 7 1) (line 3.5 6) (close))))

;; ---- which heading ------------------------------------------------------------------------------------

(define (shown el) (hash-ref (element-data el) 'shown #f))      ; (list x y height start), in the layer, or #f
(define (text-of el) (let ([text (property el 'text-element)]) (and text (text-view? text) text)))
(define (from-text el text)      ; -> how far the text is from the layer's corner
  (define-values (mine its) (values (element-absolute-bounds el) (element-absolute-bounds text)))
  (values (- (rect-x its) (rect-x mine)) (- (rect-y its) (rect-y mine))))

(define (heading-under el e)
  (define text (text-of el))
  (define-values (dx dy) (if text (from-text el text) (values 0 0)))
  (define-values (x y) (values (- (event-x e) dx) (- (event-y e) dy)))
  (define its (and text (element-absolute-bounds text)))
  (define place (and text (< -1 x (rect-w its)) (< -1 y (rect-h its)) (text-view-position-at text x y)))
  (define heading (and place ((property el 'heading-at) place)))
  (define at (and heading (where el heading)))
  (and at (<= (second at) (event-y e) (+ (second at) (third at))) at))
;; Beside the first row of a heading. Its marks may be hidden, and then have no place.
(define (where el heading)
  (define text (text-of el))
  (define rects (if text (text-view-range-rects text (first heading) (second heading)) '()))
  (cond [(null? rects) #f]
        [else (define-values (dx dy) (from-text el text))
              (define r (first rects))
              (list (max 0 (- (+ dx (rect-x r)) room)) (+ dy (rect-y r)) (rect-h r) (first heading))]))
;; What the triangle that shows stands for. The text may have been scrolled or changed since the pointer moved: then it stands for nothing.
(define (now el)
  (define at (shown el))
  (define heading (and at (text-of el) ((property el 'heading-at) (fourth at))))
  (and heading (equal? at (where el heading)) heading))

(define (show! el at)
  (unless (equal? at (shown el))
    (define mark (second (element-children el)))
    (hash-set! (element-data el) 'shown at)
    (if at (watch! el) (forget! el))
    (define heading (now el))
    (when heading (set-property! mark 'collapsed? (third heading)))
    (set-property! mark 'visible? (and at #t))
    (invalidate! el '(arrange paint))))
;; While a triangle shows, each frame looks whether it still stands beside its heading, and how it points: the text can be scrolled or changed by anybody.
(define (watch! el)
  (define root (element-root-of el))
  (unless (hash-ref (element-data el) 'watch #f)
    (define (look! _root)
      (define heading (and (eq? (element-root-of el) root) (now el)))
      (cond [heading (set-property! (second (element-children el)) 'collapsed? (third heading))]
            [(eq? (element-root-of el) root) (show! el #f)]
            [else (forget! el)]))
    (hash-set! (element-data el) 'watch (cons root look!))
    (root-add-frame-hook! root look!)))
(define (forget! el)
  (define its (hash-ref (element-data el) 'watch #f))
  (when its
    (hash-remove! (element-data el) 'watch)
    (root-remove-frame-hook! (car its) (cdr its))))
