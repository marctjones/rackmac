#lang racket/base
;; The drawing in an SVG file as a part that changes it needs it (docs/SVG.md, "Changing one"): the things in it, which of them is chosen, and that as what commands are about.
(require racket/contract/base racket/match racket/string (only-in "../rally/rally/draw.rkt" picture? render-picture) "../rackmac-svg/edit.rkt" (only-in "../rackmac-svg/main.rkt" looks-like-svg?) "../rackmac-kernel/presentation.rkt" "../rackmac-kernel/presented.rkt"
         (only-in "../rackmac-kernel/window.rkt" kernels-own) "elsewhere.rkt" "shown-picture.rkt")
(provide
 things? same-things? things-places thing-words things-with-color things-with-words things-without-all things-with-added thing-holds-words? thing-size things-with-size things-with-alignment things-with-order things-grouped things-ungrouped thing-group?
 things-connected things-with-pasted things-with-page-fitted things-bytes empty-drawing bytes-difference bytes-with-difference place/c
 (contract-out
  ;; Of a file's bytes, or #f where it can only be looked at. It takes its time once, and then is kept for as long as somebody has the bytes.
  [drawing-things (-> bytes? (or/c #f things?))]
  ;; Put elsewhere, each from its box to another, or from its ends to others, as a picture-view's #:on-put says; or why not.
  [things-with-put (-> things? (listof place/c) list? list? (or/c string? bytes?))]
  ;; What is copied, as bytes for the clipboard; and what those are, or those of a drawing's file: the things of the drawing it came from and the places, or #f.
  [things->clip (-> things? (listof place/c) bytes?)]
  [clip->things (-> bytes? (or/c #f (cons/c things? (listof place/c))))]
  [drawing-picture (-> things? (listof place/c) (or/c #f picture?))]          ; of these alone; #f for very much of it
  [places-title (-> things? (cons/c place/c (listof place/c)) string?)]                 ; what they are, for the person
  [drawing-selection (-> things? (listof place/c) any/c)]          ; #f for none
  [drawing-selection-places (-> any/c (listof place/c))]
  ;; The places, when what was chosen stands there still among these things; or #f, as after one before it was taken out.
  [drawing-selection-places-in (-> any/c things? (or/c #f (listof place/c)))]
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

(define (things-with-put v places froms tos)
  (define (numbers all) (if (pair? (car all)) (list (car (car all)) (cdr (car all)) (car (cadr all)) (cdr (cadr all))) all))
  (define (near? a b) (let ([size (apply max 1e-6 (map abs a))]) (andmap (lambda (x y) (< (abs (- x y)) (* 0.01 size))) a b)))
  (define (there? place from)
    (define now (if (pair? (car from)) (thing-ends v place) (thing-box v place)))
    (and now (near? (numbers now) (numbers from))))
  (if (andmap there? places froms) (things-with-moves v (map list places froms tos)) "The drawing has changed since. Try it again."))

;; A line with the places, and then all of the file, since what is copied may be drawn with other things in it.
(define (things->clip v places) (bytes-append (string->bytes/latin-1 (string-join (for/list ([p (in-list places)]) (string-join (map number->string p) ".")) " ")) #"\n" (things-bytes v)))
(define (clip->things bs)
  (match (regexp-match #px#"^([0-9][0-9. ]*)\n(.*)$" bs)
    [(list _ places file)
     (define v (drawing-things (bytes->immutable-bytes file)))
     (and v (cons v (for/list ([p (in-list (string-split (bytes->string/latin-1 places)))]) (filter values (map string->number (string-split p "."))))))]
    ;; the text of a drawing, as another program or a page copies it: all that is in it
    [_ (let ([v (drawing-things (bytes->immutable-bytes bs))]) (and v (cons v (things-places v))))]))
(define-values (most-side most-of-it most-bytes) (values 4000 2000 200000))      ; what more there is takes seconds, while the person waits for Copy
(define (drawing-picture v places)
  (define alone (and (<= (length places) most-of-it) (things-alone v places)))
  (define shown (and (bytes? alone) (<= (bytes-length alone) most-bytes) (with-handlers ([exn:fail? (lambda (_) #f)]) (read-shown alone))))
  (and shown
       (let* ([w (shown-picture-width shown)] [h (shown-picture-height shown)] [k (min 2 (/ most-side (max w h)))])
         (define-values (wide high) (values (max 1 (round (* k w))) (max 1 (round (* k h)))))
         (render-picture wide high (lambda (g) (draw-shown! g shown 0 0 wide high))))))

(define most-said 60)
(define (thing-title v place)
  (define kind (thing-kind v place))
  (cond [(thing-words v place) => (lambda (words) (string-append (if (member kind '("text" "switch" "foreignObject")) "Words" (kind-title kind)) ": " (if (> (string-length words) most-said) (string-append (substring words 0 most-said) "\u2026") words)))]
        [else (kind-title kind)]))
(define (kind-title kind)
  (case kind
    [("rect") "Rectangle"] [("circle") "Circle"] [("ellipse") "Oval"] [("line") "Line"] [("arrow") "Arrow"] [("image") "Picture"] [("g" "a") "Group"] [("text" "switch" "foreignObject") "Words"]
    [else "Shape"]))

(struct chosen-things (things places)
  #:methods gen:presentable
  [(define (present-title c) (places-title (chosen-things-things c) (chosen-things-places c)))
   (define (present-text c) (string-join (filter values (map (lambda (p) (thing-words (chosen-things-things c) p)) (chosen-things-places c))) "\n"))])
(define (places-title v places) (if (= (length places) 1) (thing-title v (car places)) (format "~a things" (length places))))
(define (drawing-selection v places) (and (pair? places) (chosen-things v places)))
(define (drawing-selection-places c) (if (chosen-things? c) (chosen-things-places c) '()))
(define (drawing-selection-places-in c v) (and (chosen-things? c) (same-things? (chosen-things-things c) v) (chosen-things-places c)))
(define (drawing-selection-in s)
  (and (subject? s) (for/first ([p (in-list (subject-selection s))] #:when (and (presented? p) (chosen-things? (presented-value p)))) (presented-value p))))
