#lang racket/base
;; A picture file's bytes as pixels to draw: for the pictures a person opens (pictures.rkt) and those on slides (slide-pictures.rkt).
(require racket/contract/base
         (only-in "../rally/draw.rkt" current-picture-limit draw-image-scaled! picture-size read-picture render-picture))
(provide
 (contract-out
  ;; levels: the picture, then each half as large as the one before. Drawing one much smaller than it is leaves pixels out, so the level nearest
  ;; above the size it shows at is drawn.
  [struct shown-picture ([width exact-positive-integer?] [height exact-positive-integer?] [levels vector?]) #:omit-constructor]
  ;; It takes its time, and Rally does one at a time. exn:fail:user says why it cannot be shown.
  [read-shown (-> bytes? shown-picture?)]))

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
