#lang racket/base
;; `(require rackmac/pictures)` in a part with (view elements): a picture file as bytes, and the element that shows one (docs/PICTURES.md). Nothing here
;; reads or writes a file. Rally decodes PNG, JPEG, GIF, of which the first picture shows, and BMP; a photo is turned as its camera says.
(require racket/contract/base racket/math
         (only-in "../rally/main.rkt" set-property!)
         (only-in "../rally/behavior.rkt" zoom-behavior)
         (only-in "../rally/draw.rkt" call-with-clip current-picture-limit draw-image-scaled! fill-rect! gfx-backing-scale picture-size read-picture render-picture size)
         (only-in "../rally/element.rkt" define-element element-data element-size event-mods event-type event-x event-y has-state? invalidate! key-event-key key-event?
                  pointer-event-button pointer-event-clicks pointer-event? properties property run-callback! size-h size-w takes/c wheel-event-dx
                  wheel-event-dy wheel-event? wheel-step)
         (only-in "../rackmac-elements/handed.rkt" provide-handed) (only-in "../rackmac-kernel/window.rkt" kernels-own)
         "elsewhere.rkt" "picture-place.rkt")
(provide
 shown-picture? shown-picture-width shown-picture-height
 (contract-out
  [picture-format (-> bytes? (or/c #f 'png 'jpeg 'gif 'bmp))]                 ; by how the bytes begin
  ;; It takes its time, on another processor: for a derived or start-work. A string says why it cannot be shown.
  [read-shown-picture (-> bytes? (or/c string? shown-picture?))]
  [picture-view-size (-> picture-view? (or/c 'fit real?))]))
;; (picture-view shown #:name string #:on-zoom (lambda (zoom) any)) -> the element. zoom: 'fit, or how large each of its pixels is.
;; (picture-view-zoom! element zoom): 'fit, a number, or 'in or 'out for a step.
;; The provide-handed is at the end.

(define (picture-format bs)
  (cond [(regexp-match? #rx#"^\211PNG\r\n\32\n" bs) 'png]
        [(regexp-match? #rx#"^\377\330\377" bs) 'jpeg]
        [(regexp-match? #rx#"^GIF8[79]a" bs) 'gif]
        [(regexp-match? #rx#"^BM" bs) 'bmp]
        [else #f]))

;; ---- reading ----------------------------------------------------------------------------------------

;; levels: the picture, then each half as large as the one before. Drawing one much smaller than it is leaves pixels out, so the level nearest above
;; the size it shows at is drawn.
(struct shown-picture (width height levels) #:authentic)

(define most-pixels 64000000)      ; four bytes each, for as long as it shows
(define small-enough 256)
(define (levels-of picture wide high)
  (let halve ([p picture] [wide wide] [high high] [all '()])
    (if (<= (max wide high) small-enough)
        (list->vector (reverse (cons p all)))
        (let ([w (max 1 (quotient (add1 wide) 2))] [h (max 1 (quotient (add1 high) 2))])
          (halve (render-picture w h (lambda (g) (draw-image-scaled! g p 0 0 w h))) w h (cons p all))))))
(define (read-shown bytes)
  (define p
    (parameterize ([current-picture-limit most-pixels])
      (read-picture bytes #:too-large
                    (lambda (wide high)
                      (raise-user-error (format "This picture has ~a \u00D7 ~a pixels. Rackmac shows pictures of up to ~a million pixels." wide high (quotient most-pixels 1000000)))))))
  (unless p (raise-user-error "This picture cannot be shown. It is damaged."))
  (define-values (wide high) (picture-size p))
  (shown-picture wide high (levels-of p wide high)))
(define read-shown-picture (kernels-own (lambda (bytes) (elsewhere 'read-picture (lambda () (read-shown bytes))))))

;; ---- the element ------------------------------------------------------------------------------------

;; What the person did to it is in its data: zoom, and x and y, the point of the picture in the middle. held: where a drag was last.
(define (its el key default) (hash-ref (element-data el) key default))
(define (put! el key v) (hash-set! (element-data el) key v))
(define (picture-view-size el) (its el 'zoom 'fit))

(define (extents el) (let ([p (property el 'shown)]) (values (shown-picture-width p) (shown-picture-height p))))
(define (room el) (let ([s (element-size el)]) (values (size-w s) (size-h s))))
(define (fitting el w h) (let-values ([(wide high) (extents el)]) (fit-zoom wide high w h)))
(define (zoom-in-room el w h) (let ([z (picture-view-size el)]) (if (eq? z 'fit) (fitting el w h) z)))
(define (middle el) (let-values ([(wide high) (extents el)]) (values (its el 'x (/ wide 2)) (its el 'y (/ high 2)))))

(define (paint el g w h)
  (define p (property el 'shown))
  (when (and p (positive? w) (positive? h))
    (define-values (wide high) (extents el))
    (define-values (mx my) (middle el))
    (define zoom (zoom-in-room el w h))
    (define scale (gfx-backing-scale g))
    (define (whole v) (/ (round (* v scale)) scale))
    (define-values (x y) (values (whole (start-of mx wide zoom w)) (whole (start-of my high zoom h))))
    (define-values (its-w its-h) (values (* zoom wide) (* zoom high)))
    (define levels (shown-picture-levels p))
    (call-with-clip g 0 0 w h
      (lambda ()
        ;; what can be seen through is on white, as on paper, whatever the window's colours are
        (define-values (left top) (values (max 0 x) (max 0 y)))
        (fill-rect! g "#ffffff" left top (max 0 (- (min w (+ x its-w)) left)) (max 0 (- (min h (+ y its-h)) top)))
        (draw-image-scaled! g (vector-ref levels (level-for (* zoom scale) (vector-length levels))) x y its-w its-h)))))

;; at-x, at-y: the point of the pane that stays where it is.
(define (zoom-to! el new [at-x #f] [at-y #f])
  (define-values (w h) (room el))
  (cond
    [(eq? new 'fit) (put! el 'zoom 'fit)]
    [else
     (define-values (wide high) (extents el))
     (define-values (mx my) (middle el))
     (define old (zoom-in-room el w h))
     (define zoom (held-zoom new (fitting el w h)))
     (put! el 'x (middle-about mx wide old zoom w (or at-x (/ w 2))))
     (put! el 'y (middle-about my high old zoom h (or at-y (/ h 2))))
     (put! el 'zoom zoom)])
  (invalidate! el '(paint))
  (run-callback! el 'on-zoom (picture-view-size el)))
(define (picture-view-zoom! el to)
  (define-values (w h) (room el))
  (zoom-to! el (case to [(in out) (next-zoom (zoom-in-room el w h) (eq? to 'in))] [else to])))

;; By so many pixels of the pane. Whether it moved.
(define (move! el dx dy)
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define-values (mx my) (middle el))
  (define zoom (zoom-in-room el w h))
  (define-values (from-x from-y) (values (held-middle mx wide zoom w) (held-middle my high zoom h)))
  (define-values (x y) (values (held-middle (+ from-x (/ dx zoom)) wide zoom w) (held-middle (+ from-y (/ dy zoom)) high zoom h)))
  (put! el 'x x)
  (put! el 'y y)
  (define moved? (not (and (= x from-x) (= y from-y))))
  (when moved? (invalidate! el '(paint)))
  moved?)
(define (room-to-move el)
  (define-values (w h) (room el))
  (define-values (wide high) (extents el))
  (define zoom (zoom-in-room el w h))
  (append (if (> (* zoom wide) w) '(x) '()) (if (> (* zoom high) h) '(y) '())))

(define key-step 40)
(define (on-key el key)
  (case key
    [(left) (move! el (- key-step) 0)] [(right) (move! el key-step 0)]
    [(up) (move! el 0 (- key-step))] [(down) (move! el 0 key-step)]
    [else #f]))
(define (on-event el e)
  (cond
    [(not (property el 'shown)) #f]
    [(zoom-behavior el e (lambda (by) (let-values ([(w h) (room el)]) (zoom-to! el (* by (zoom-in-room el w h)) (event-x e) (event-y e))))) #t]
    [(wheel-event? e) (move! el (* wheel-step (wheel-event-dx e)) (* wheel-step (wheel-event-dy e)))]
    [(key-event? e) (and (eq? (event-type e) 'key-down) (null? (event-mods e)) (on-key el (key-event-key e)))]
    [(pointer-event? e)
     (case (event-type e)
       [(pointer-down)
        (and (eq? (pointer-event-button e) 'left)
             (begin (put! el 'held (cons (event-x e) (event-y e)))
                    ;; twice: between all of it and its own size, there
                    (when (= (pointer-event-clicks e) 2)
                      (if (eq? (picture-view-size el) 'fit) (zoom-to! el 1 (event-x e) (event-y e)) (zoom-to! el 'fit)))
                    #t))]
       [(pointer-move)
        (define held (its el 'held #f))
        (and held (has-state? el 'pressed)
             (begin (put! el 'held (cons (event-x e) (event-y e)))
                    (move! el (- (car held) (event-x e)) (- (cdr held) (event-y e)))
                    #t))]
       [(pointer-up) (put! el 'held #f) #f]
       ;; so that a right click opens the document's menu
       [else #f])]
    [else #f]))

(define-element picture-view
  #:keeps '(zoom x y)
  #:properties (properties [shown #f paint accessibility #:contract (or/c #f shown-picture?)]
                           [on-zoom #f #:contract (or/c #f (takes/c (-> (or/c 'fit real?) any)))])
  #:content 'shown
  #:intrinsic (lambda (el) (if (property el 'shown) (let-values ([(wide high) (extents el)]) (size wide high)) (size 0 0)))
  #:paint paint
  #:hit (lambda (_el _x _y) #t)
  #:on-event on-event
  #:pans (lambda (el) (if (property el 'shown) (room-to-move el) '()))
  #:cursor (lambda (el _x _y) (and (property el 'shown) (pair? (room-to-move el)) (if (has-state? el 'pressed) 'grabbing 'grab)))
  #:focusable? #t
  #:role 'image)
(provide picture-view?)
(provide-handed picture-view picture-view-zoom!)
