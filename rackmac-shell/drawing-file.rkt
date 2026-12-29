#lang racket/base
;; The drawing in an SVG file as a part that changes it needs it (docs/SVG.md, "Changing one"): the things in it, what another file of it would be, and some of them as a picture.
(require racket/contract/base (only-in "../rally/rally/draw.rkt" picture? render-picture) (rename-in "../rackmac-svg/edit.rkt" [empty-drawing its-empty-drawing]) (only-in "../rackmac-svg/main.rkt" looks-like-svg?)
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" "shown-picture.rkt")
(provide
 things? same-things? things-places thing-kind thing-words things-with-color things-with-words things-without-all things-with-added thing-holds-words? thing-size things-with-size things-with-alignment things-with-order things-grouped things-ungrouped thing-group?
 things-connected things-with-pasted things-with-moves things-with-page-fitted things-bytes empty-drawing bytes-difference bytes-with-difference
 (contract-out
  ;; Of a file's bytes, or #f where it can only be looked at. It takes its time once, and then is kept for as long as somebody has the bytes.
  [drawing-things (-> bytes? (or/c #f things?))]
  [drawing-picture (-> things? (listof place/c) (or/c #f picture?))]))          ; of these alone; #f for very much of it

(define (empty-drawing) its-empty-drawing)
(define kept (make-ephemeron-hasheq))      ; the things have the bytes themselves
(define drawing-things
  (kernels-own
   (lambda (bytes)
     (hash-ref kept bytes
               (lambda ()
                 (define its (and (looks-like-svg? bytes) (elsewhere 'read-things #:parallel? #f (lambda () (read-things bytes)))))
                 (define v (and (things? its) its))
                 (hash-set! kept bytes v)
                 v)))))

(define-values (most-side most-of-it most-bytes) (values 4000 2000 200000))      ; what more there is takes seconds, while the person waits for Copy
(define (drawing-picture v places)
  (define alone (and (<= (length places) most-of-it) (things-alone v places)))
  (define shown (and (bytes? alone) (<= (bytes-length alone) most-bytes) (with-handlers ([exn:fail? (lambda (_) #f)]) (read-shown alone))))
  (and shown
       (let* ([w (shown-picture-width shown)] [h (shown-picture-height shown)] [k (min 2 (/ most-side (max w h)))])
         (define-values (wide high) (values (max 1 (round (* k w))) (max 1 (round (* k h)))))
         (render-picture wide high (lambda (g) (draw-shown! g shown 0 0 wide high))))))
