#lang racket/base
;; The drawing in an SVG file as a part that changes it needs it (docs/SVG.md, "Changing one"): the things in it, which of them is chosen, and that as what commands are about.
(require racket/contract/base "../rackmac-svg/edit.rkt" (only-in "../rackmac-svg/main.rkt" looks-like-svg?) "../rackmac-kernel/presentation.rkt" "../rackmac-kernel/presented.rkt"
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt")
(provide
 things? things-places thing-words things-with-color things-with-words things-without things-with-added bytes-difference bytes-with-difference
 (contract-out
  ;; Of a file's bytes, or #f where it can only be looked at. It takes its time once, and then is kept for as long as somebody has the bytes.
  [drawing-things (-> bytes? (or/c #f things?))]
  ;; Put elsewhere, from its box to another, or from its ends to others, as a picture-view's #:on-put says; or why not.
  [things-with-put (-> things? place/c list? list? (or/c string? bytes?))]
  [thing-title (-> things? place/c string?)]                 ; what it is, for the person
  [drawing-selection (-> things? (or/c #f place/c) any/c)]
  [drawing-selection-place (-> any/c (or/c #f place/c))]
  ;; The place, when what was chosen stands there still among these things; or #f, as after one before it was taken out.
  [drawing-selection-place-in (-> any/c things? (or/c #f place/c))]
  [drawing-selection-in (-> any/c any/c)]))                  ; the one of these that a command's context-subject has, or #f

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

(define (things-with-put v place from to)
  (define now (if (pair? (car from)) (thing-ends v place) (thing-box v place)))
  (define (numbers all) (if (pair? (car all)) (append* all) all))
  (define (append* all) (list (car (car all)) (cdr (car all)) (car (cadr all)) (cdr (cadr all))))
  (define (near? a b) (let ([size (apply max 1e-6 (map abs a))]) (andmap (lambda (x y) (< (abs (- x y)) (* 0.01 size))) a b)))
  (cond [(not (and now (near? (numbers now) (numbers from)))) "The drawing has changed since. Try it again."]
        [(pair? (car from)) (things-with-ends v place (car to) (cadr to))]
        [else (things-with-box v place from to)]))

(define most-said 60)
(define (thing-title v place)
  (define kind (thing-kind v place))
  (cond [(thing-words v place) => (lambda (words) (string-append "Words: " (if (> (string-length words) most-said) (string-append (substring words 0 most-said) "\u2026") words)))]
        [else (case kind
                [("rect") "Rectangle"] [("circle") "Circle"] [("ellipse") "Oval"] [("line") "Line"] [("arrow") "Arrow"] [("image") "Picture"] [("g" "a") "Group"] [("text" "switch" "foreignObject") "Words"]
                [else "Shape"])]))

(struct chosen-thing (things place)
  #:methods gen:presentable
  [(define (present-title c) (thing-title (chosen-thing-things c) (chosen-thing-place c)))
   (define (present-text c) (or (thing-words (chosen-thing-things c) (chosen-thing-place c)) ""))])
(define (drawing-selection v place) (and place (chosen-thing v place)))
(define (drawing-selection-place c) (and (chosen-thing? c) (chosen-thing-place c)))
(define (drawing-selection-place-in c v)
  (define place (drawing-selection-place c))
  (and place
       (= (length (things-places (chosen-thing-things c))) (length (things-places v)))
       (equal? (thing-kind (chosen-thing-things c) place) (thing-kind v place))
       place))
(define (drawing-selection-in s)
  (and (subject? s) (for/first ([p (in-list (subject-selection s))] #:when (and (presented? p) (chosen-thing? (presented-value p)))) (presented-value p))))
