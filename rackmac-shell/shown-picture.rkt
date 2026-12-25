#lang racket/base
;; A picture file's bytes as what is drawn, pixels or an SVG drawing: for the pictures a person opens (pictures.rkt), those in notes (text-picture.rkt), in .docx files
;; (docx.rkt) and on slides (slide-pictures.rkt).
(require racket/contract/base racket/math
         (only-in "../rally/rally/draw.rkt" current-picture-limit draw-image-scaled! gfx-backing-scale gfx? picture-size picture? read-picture render-picture)
         (only-in "../rackmac-svg/main.rkt" drawing-height drawing-missing drawing-width looks-like-drawing?) "picture-place.rkt" "svg-paint.rkt")
(provide
 (contract-out
  ;; levels: the picture, then each half as large as the one before. Drawing one much smaller than it is leaves pixels out, so the level nearest
  ;; above the size it shows at is drawn. drawing: of an SVG file, or #f; with one there may be no levels, since it is drawn sharp at every size.
  [struct shown-picture ([width exact-positive-integer?] [height exact-positive-integer?] [levels vector?] [drawing (or/c #f svg-picture?)] [missing (listof string?)])
    #:omit-constructor]
  [draw-shown! (-> gfx? shown-picture? real? real? (>/c 0) (>/c 0) void?)]          ; in this box, which has its shape
  [with-levels (-> shown-picture? shown-picture?)]                                   ; as pixels, for what can draw nothing else
  ;; It takes its time, and Rally does one at a time. exn:fail:user says why it cannot be shown.
  [read-shown (-> bytes? shown-picture?)]
  ;; The same picture with other levels.
  [shown-picture-with-levels (-> shown-picture? vector? shown-picture?)]
  ;; Its two halves: the pixels in a file, and what is drawn of them.
  [read-whole (-> bytes? picture?)]
  [shown-of (-> picture? shown-picture?)]
  [most-pixels exact-positive-integer?]
  ;; Its width and height, from the file's header alone, or #f.
  [picture-extent (-> bytes? (or/c #f (cons/c exact-positive-integer? exact-positive-integer?)))]))

;; missing: what of a drawing does not show, in words for the person.
(struct shown-picture (width height levels drawing missing) #:authentic)

(define most-pixels 64000000)      ; four bytes each, for as long as it shows
(define small-enough 256)
(define (levels-of picture wide high)
  (let halve ([p picture] [wide wide] [high high] [all '()])
    (if (<= (max wide high) small-enough)
        (list->vector (reverse (cons p all)))
        (let ([w (max 1 (quotient (add1 wide) 2))] [h (max 1 (quotient (add1 high) 2))])
          (halve (render-picture w h (lambda (g) (draw-image-scaled! g p 0 0 w h))) w h (cons p all))))))
(define (shown-picture-with-levels p levels) (shown-picture (shown-picture-width p) (shown-picture-height p) levels (shown-picture-drawing p) (shown-picture-missing p)))
(define (read-shown bytes) (if (looks-like-drawing? bytes) (read-drawing bytes) (shown-of (read-whole bytes))))

(define (read-drawing bytes)
  (define left most-pixels)      ; for all pictures in it together
  (define (read-inner inner)
    (define extent (or (picture-extent inner) '(0 . 0)))
    (set! left (- left (* (car extent) (cdr extent))))
    (when (negative? left) (raise-user-error "The pictures in this drawing are too large."))
    (shown-picture-levels (shown-of (read-whole inner))))
  (define its (read-svg-picture bytes read-inner))
  (define d (svg-picture-drawing its))
  (define (whole v) (max 1 (exact-round v)))
  (define shown (shown-picture (whole (drawing-width d)) (whole (drawing-height d)) (vector) its (append (drawing-missing d) (if (svg-picture-whole? its) '() '("pictures that are too large or damaged")))))
  (if (svg-picture-heavy? its)
      (let ([p (with-levels shown)]) (shown-picture (shown-picture-width p) (shown-picture-height p) (shown-picture-levels p) #f (shown-picture-missing p)))
      shown))
(define drawn-wide 3000)       ; or high, the pixels of a drawing where they stand in for it
(define (with-levels p)
  (define-values (wide high) (values (shown-picture-width p) (shown-picture-height p)))
  (cond
    [(positive? (vector-length (shown-picture-levels p))) p]
    [else
     (define k (/ drawn-wide (max wide high)))
     (define-values (w h) (values (max 1 (exact-round (* k wide))) (max 1 (exact-round (* k high)))))
     (shown-picture-with-levels p (levels-of (render-picture w h (lambda (g) (paint-svg! g (shown-picture-drawing p) 0 0 w))) w h))]))

(define (draw-shown! g p x y w h)
  (define levels (shown-picture-levels p))
  (cond
    [(shown-picture-drawing p) => (lambda (d) (paint-svg! g d x y w))]
    [else
     (define-values (finest _high) (picture-size (vector-ref levels 0)))
     (draw-image-scaled! g (vector-ref levels (level-for (/ (* w (gfx-backing-scale g)) finest) (vector-length levels))) x y w h)]))
(define (read-whole bytes)
  (define p
    (parameterize ([current-picture-limit most-pixels])
      (read-picture bytes #:too-large
                    (lambda (wide high)
                      (raise-user-error (format "This picture has ~a \u00D7 ~a pixels. Rackmac shows pictures of up to ~a million pixels." wide high (quotient most-pixels 1000000)))))))
  (unless p (raise-user-error "This picture cannot be shown. It is damaged."))
  p)
(define (shown-of p)
  (define-values (wide high) (picture-size p))
  (shown-picture wide high (levels-of p wide high) #f '()))
;; Kept for as long as somebody has the bytes: Rally does one thing at a time, and a command cannot wait while it writes a large picture.
(define extents (make-weak-hasheq))
(define (picture-extent bytes)
  (define (look)
    (define found (parameterize ([current-picture-limit 1]) (read-picture bytes #:too-large cons)))
    (define extent (if (picture? found) (cons 1 1) found))
    (hash-set! extents bytes extent)
    extent)
  (hash-ref extents bytes look))
