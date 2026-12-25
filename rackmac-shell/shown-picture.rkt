#lang racket/base
;; A picture file's bytes as pixels to draw: for the pictures a person opens (pictures.rkt) and those on slides (slide-pictures.rkt).
(require racket/contract/base
         (only-in "../rally/rally/draw.rkt" current-picture-limit draw-image-scaled! picture-size picture? read-picture render-picture))
(provide
 (contract-out
  ;; levels: the picture, then each half as large as the one before. Drawing one much smaller than it is leaves pixels out, so the level nearest
  ;; above the size it shows at is drawn.
  [struct shown-picture ([width exact-positive-integer?] [height exact-positive-integer?] [levels vector?]) #:omit-constructor]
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

(struct shown-picture (width height levels) #:authentic)

(define most-pixels 64000000)      ; four bytes each, for as long as it shows
(define small-enough 256)
(define (levels-of picture wide high)
  (let halve ([p picture] [wide wide] [high high] [all '()])
    (if (<= (max wide high) small-enough)
        (list->vector (reverse (cons p all)))
        (let ([w (max 1 (quotient (add1 wide) 2))] [h (max 1 (quotient (add1 high) 2))])
          (halve (render-picture w h (lambda (g) (draw-image-scaled! g p 0 0 w h))) w h (cons p all))))))
(define (shown-picture-with-levels p levels) (shown-picture (shown-picture-width p) (shown-picture-height p) levels))
(define (read-shown bytes) (shown-of (read-whole bytes)))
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
  (shown-picture wide high (levels-of p wide high)))
;; Kept for as long as somebody has the bytes: Rally does one thing at a time, and a command cannot wait while it writes a large picture.
(define extents (make-weak-hasheq))
(define (picture-extent bytes)
  (define (look)
    (define found (parameterize ([current-picture-limit 1]) (read-picture bytes #:too-large cons)))
    (define extent (if (picture? found) (cons 1 1) found))
    (hash-set! extents bytes extent)
    extent)
  (hash-ref extents bytes look))
